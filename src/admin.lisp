;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; Offline operations report. No query text, database values or network calls.

(in-package #:kairos/wire)

(defun report-storage (tx)
  (bt:with-lock-held ((kairos/transactor::transactor-lock tx))
    (let ((wal (kairos/transactor:transactor-wal tx)))
      (list :head (kairos/transactor:db-basis tx)
            :writer (cond ((null wal) "In memory")
                          ((kairos/transactor::transactor-write-failure tx) "Recovery required")
                          ((kairos/storage/wal:wal-incomplete-p wal) "Torn log")
                          ((not (kairos/storage/wal::wal-stream wal)) "Closed")
                          (t "Open"))
            :bytes (when wal (kairos/storage/wal:wal-position wal))
            :checkpoint (and wal (kairos/checkpoint:checkpoint-exists-p
                                  (kairos/storage/wal:wal-path wal)))
            :encrypted (and wal (not (null (kairos/storage/wal:wal-encryption-key wal))))))))

(defun write-admin-report (server path)
  "Write a standalone, read-only HTML snapshot to a new PATH.
Samples storage and server metrics separately. Does not expose query text."
  (let* ((storage (report-storage (wire-server-transactor server)))
         (metrics (kairos/metrics:metrics-snapshot (wire-server-metrics server)))
         (slow (getf metrics :slow-queries))
         (active (bt:with-lock-held ((wire-server-conn-lock server))
                   (length (wire-server-handlers server)))))
    (with-open-file (out path :direction :output :if-exists :error :external-format :utf-8)
      (write-string "<!doctype html><html lang='en'><meta charset='utf-8'>
<meta name='viewport' content='width=device-width,initial-scale=1'>
<title>Kairos | Operations</title>
<style>
*{box-sizing:border-box}
body{margin:auto;padding:4vw;width:min(100%,1040px);color:#16332c;
background:linear-gradient(115deg,#f8f6ea,#eaeede);font:16px Georgia,serif;min-height:100vh}
header,footer,dt,summary{font:13px 'IBM Plex Mono','DejaVu Sans Mono',monospace}
header,footer,dl{display:flex;justify-content:space-between;align-items:baseline;gap:1em}
header{border-bottom:3px solid;padding-bottom:14px;text-transform:uppercase;letter-spacing:.08em}
strong{background:#16332c;color:#faf8ed;padding:7px 10px}
h1{font:normal clamp(40px,7vw,84px)/1 Georgia,serif;letter-spacing:-.055em;margin:48px 0 12px}
h2{font-size:26px;font-weight:normal;margin:0 0 12px}
article{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(320px,100%),1fr));gap:5vw;margin:48px 0}
dl{border-top:1px solid #16332c40;padding:12px 0;margin:0}
dd{margin:0;font-variant-numeric:tabular-nums;text-align:right}
summary{cursor:pointer;padding:18px 0;color:#9a421e;border-top:2px solid}
footer{margin-top:32px;flex-wrap:wrap;font-size:12px}
@media(max-width:480px){header{font-size:11px}body{padding:6vw}h1{margin-top:32px}}
@media print{body{background:white}}
</style><header><strong>Kairos</strong> Operations / Snapshot</header><main>" out)
      (format out "<h1>Basis ~:D</h1>Writer: ~A &nbsp; / &nbsp; Listener: ~A"
              (getf storage :head) (getf storage :writer)
              (if (wire-server-running-p server) "Running" "Stopped"))
      (flet ((row (label value)
               (format out "<dl><dt>~A</dt><dd>~A</dd></dl>" label value)))
        (write-string "<article><section><h2>Storage</h2>" out)
        (row "Log bytes" (if (getf storage :bytes) (format nil "~:D" (getf storage :bytes)) "None"))
        (row "Checkpoint" (if (getf storage :checkpoint) "Present" "Absent"))
        (row "Log encryption" (if (getf storage :encrypted) "On" "Off"))
        (row "Wire transactions" (getf metrics :transact-count))
        (row "Datoms submitted" (getf metrics :transact-datom-count))
        (write-string "</section><section><h2>Traffic</h2>" out)
        (row "Open handlers" active)
        (row "Connections" (getf metrics :connection-count))
        (row "Queries" (getf metrics :query-count))
        (row "Mean latency" (format nil "~,2F ms" (* 1000 (getf metrics :query-time-mean))))
        (row "Cache hit rate" (if (plusp (+ (getf metrics :cache-hit-count)
                                            (getf metrics :cache-miss-count)))
                                  (format nil "~,1F%" (* 100 (getf metrics :cache-hit-rate)))
                                  "No samples"))
        (format out "</section></article><details><summary>Recent slow queries (~D)</summary>"
                (length slow))
        (loop for (duration . nil) in slow for i from 1 do
          (row (format nil "Sample ~D" i) (format nil "~,2F ms" (* 1000 duration))))
        (unless slow (write-string "<p>No slow queries recorded.</p>" out)))
      (multiple-value-bind (s m h day month year) (get-decoded-time)
        (format out "</details></main><footer><span>Read only / local time</span>
<time>~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D</time></footer></html>"
                year month day h m s)))
    path))
