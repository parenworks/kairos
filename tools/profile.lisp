;;;; tools/profile.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Performance profiling harness for Kairos using SBCL's statistical
;;;; profiler (sb-sprof).  Runs representative read and write workloads,
;;;; captures flat + call-graph reports, and renders visual graphs via
;;;; Graphviz.
;;;;
;;;; Usage:
;;;;   sbcl --non-interactive --load tools/profile.lisp
;;;;
;;;; Outputs are written to profile-results/:
;;;;   - <scenario>-flat.txt    sb-sprof flat report
;;;;   - <scenario>-graph.txt   sb-sprof call-graph report
;;;;   - <scenario>-bars.dot    Graphviz source for hot-function bar chart
;;;;   - <scenario>-bars.svg    Rendered bar chart
;;;;   - <scenario>-callgraph.dot  Graphviz source for call graph
;;;;   - <scenario>-callgraph.svg  Rendered call graph
;;;;   - summary.txt           Consolidated findings
;;;;
;;;; Requirements: SBCL with sb-sprof contrib, graphviz (dot) on PATH.

(require :asdf)
(push #p"./" asdf:*central-registry*)
(asdf:load-system :kairos)
(require :sb-sprof)

(defparameter *results-dir* "profile-results/")
(defparameter *entities* 600
  "Number of entities for the read-workload database.")
(defparameter *query-repeats* 50
  "Repetitions of the query workload inside the profiling loop.")
(defparameter *write-batch* 4000
  "Number of transactions in the write workload.")

;; ── Schema ──

(defun make-profile-schema ()
  (kairos/schema:make-schema
   (make-instance 'kairos/schema:attribute
                  :name :person/name :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+)
   (make-instance 'kairos/schema:attribute
                  :name :person/age :type kairos/schema:+type-integer+
                  :cardinality kairos/schema:+card-one+)
   (make-instance 'kairos/schema:attribute
                  :name :person/email :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+)
   (make-instance 'kairos/schema:attribute
                  :name :person/employer :type kairos/schema:+type-ref+
                  :cardinality kairos/schema:+card-one+)
   (make-instance 'kairos/schema:attribute
                  :name :company/name :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+)))

;; ── Workloads ──

(defun build-read-db (n)
  "Build a transactor with N entities (4 datoms each) for read profiling."
  (let* ((schema (make-profile-schema))
         (tx (kairos/transactor:make-transactor :schema schema)))
    (dotimes (i n)
      (let ((eid (1+ i)))
        (kairos/transactor:transact
         tx
         (list (kairos/datom:make-datom eid :person/name (format nil "Person-~D" eid))
               (kairos/datom:make-datom eid :person/age (mod (* eid 7) 90))
               (kairos/datom:make-datom eid :person/email (format nil "p~D@x.com" eid))
               (kairos/datom:make-datom eid :person/employer (mod eid 10))))))
    tx))

(defun query-workload (db schema repeats)
  "Run a mix of Datalog queries REPEATS times."
  (dotimes (k repeats)
    ;; 3-way join
    (kairos/query/executor:execute-query
     '(q :select (?name ?company)
        :where ((?p :person/name ?name)
                (?p :person/employer ?c)
                (?c :company/name ?company)))
     :db db :schema schema)
    ;; single-pattern scan
    (kairos/query/executor:execute-query
     '(q :select (?p ?age)
        :where ((?p :person/age ?age)))
     :db db :schema schema)
    ;; predicate filter
    (kairos/query/executor:execute-query
     '(q :select (?name)
        :where ((?p :person/name ?name)
                (?p :person/age ?age)
                (> ?age 40)))
     :db db :schema schema)))

(defun write-workload (n)
  "Run N single-datom-pair transactions against a fresh transactor."
  (let ((tx (kairos/transactor:make-transactor :schema (make-profile-schema))))
    (dotimes (i n)
      (let ((eid (+ 10000 i)))
        (kairos/transactor:transact
         tx
         (list (kairos/datom:make-datom eid :person/name (format nil "W~D" eid))
               (kairos/datom:make-datom eid :person/age (mod i 90))
               (kairos/datom:make-datom eid :person/email (format nil "w~D@x.com" eid))
               (kairos/datom:make-datom eid :person/employer (mod eid 10))))))))

(defun encrypted-write-workload (n)
  "Run N transactions through a WAL with encryption-at-rest enabled.
Measures the crypto overhead on the write path."
  (let* ((master (kairos/crypto:generate-master-secret))
         (key (kairos/crypto:derive-keys master))
         (path (format nil "/tmp/kairos-profile-enc-wal-~D.bin" (get-universal-time)))
         (tx (kairos/transactor:make-transactor
              :schema (make-profile-schema)
              :wal (kairos/storage/wal:make-wal path :encryption-key key))))
    (unwind-protect
         (dotimes (i n)
           (let ((eid (+ 10000 i)))
             (kairos/transactor:transact
              tx
              (list (kairos/datom:make-datom eid :person/name (format nil "W~D" eid))
                    (kairos/datom:make-datom eid :person/age (mod i 90))
                    (kairos/datom:make-datom eid :person/email (format nil "w~D@x.com" eid))
                    (kairos/datom:make-datom eid :person/employer (mod eid 10))))))
      (kairos/storage/wal:wal-close (kairos/transactor:transactor-wal tx))
      (when (probe-file path) (delete-file path)))))

(defun crypto-workload (n)
  "Pure crypto workload: encrypt+decrypt N records of 1KB each.
Isolates the crypto cost from the database overhead."
  (let* ((master (kairos/crypto:generate-master-secret))
         (key (kairos/crypto:derive-keys master))
         (plaintext (make-array 1024 :element-type '(unsigned-byte 8))))
    (dotimes (i 1024)
      (setf (aref plaintext i) (random 256)))
    (dotimes (i n)
      (kairos/crypto:decrypt (kairos/crypto:encrypt plaintext key) key))))

;; ── Profiling driver ──

(defun capture-report (type max)
  "Capture an sb-sprof report of TYPE to a string."
  (with-output-to-string (s)
    (let ((*standard-output* s))
      (sb-sprof:report :type type :max max))))

(defun run-scenario (name fn &key (mode :cpu) (max-samples 10000)
                                    (sample-interval 0.005) (report-max 25))
  "Run FN under sb-sprof and write flat + graph reports to *RESULTS-DIR*."
  (format t "~&~&=== Profiling ~A (mode ~A, ~D samples) ===~%"
          name mode max-samples)
  (force-output)
  (setq sb-sprof:*sample-interval* sample-interval)
  (sb-sprof:with-profiling (:reset t :mode mode :max-samples max-samples
                            :loop t :show-progress nil :report nil)
    (funcall fn))
  (let ((flat (capture-report :flat report-max))
        (graph (capture-report :graph (min report-max 15))))
    (write-file (strcat *results-dir* name "-flat.txt") flat)
    (write-file (strcat *results-dir* name "-graph.txt") graph)
    (format t "~&=== ~A reports written ===~%" name)
    (force-output)
    (values flat graph)))

;; ── Report parsing ──

(defun parse-flat-report (text)
  "Parse an sb-sprof flat report into a list of (count pct total-pct name)."
  (let ((entries '()))
    (dolist (line (cl-ppcre:split "\\n" text))
      (cl-ppcre:register-groups-bind (count pct total-pct name)
          ("^\\s*\\d+\\s+(\\d+)\\s+([0-9.]+)\\s+\\d+\\s+([0-9.]+)\\s+\\d+\\s+[0-9.]+\\s+-\\s+(.+)$"
           line)
        (push (list (parse-integer count)
                    (read-from-string pct)
                    (read-from-string total-pct)
                    (string-trim " " name))
              entries)))
    (nreverse entries)))

(defun parse-graph-report (text)
  "Parse an sb-sprof graph report into (nodes edges).
NODES: list of (id name self-count self-pct total-count total-pct).
EDGES: list of (caller-name callee-name count).

The sb-sprof graph report groups entries as: caller lines, then a
center line, then callee lines.  We scan line-by-line, tracking
whether we are before or after the most recent center line."
  (let ((nodes (make-hash-table :test 'equal))
        (edges '())
        (callers '())            ; buffered caller lines for the next center
        (current-name nil)
        (after-center-p nil))    ; T once we've seen a center line
    (flet ((center-line-p (line)
             (cl-ppcre:scan "^\\s*\\d+\\s+[0-9.]+\\s+\\d+\\s+[0-9.]+\\s+.+?\\s+\\[\\d+\\]\\s*$"
                            line))
           (parse-center (line)
             (cl-ppcre:register-groups-bind (sc sp tc tp nm id)
                 ("^\\s*(\\d+)\\s+([0-9.]+)\\s+(\\d+)\\s+([0-9.]+)\\s+(.+?)\\s+\\[(\\d+)\\]\\s*$"
                  line)
               (values (string-trim " " nm) id
                       (parse-integer sc)
                       (read-from-string sp)
                       (parse-integer tc)
                       (read-from-string tp))))
           (parse-edge-line (line)
             (cl-ppcre:register-groups-bind (cnt pct nm id)
                 ("^\\s*(\\d+)\\s+([0-9.]+)\\s+(.+?)\\s+\\[(\\d+)\\]\\s*$"
                  line)
               (declare (ignore pct))
               (values (string-trim " " nm) id (parse-integer cnt)))))
      (with-input-from-string (in text)
        (loop for line = (read-line in nil nil) while line do
          (let ((trimmed (string-trim " " line)))
            (cond
              ((string= trimmed "")            ; blank line: end of an entry
               (setq after-center-p nil
                     callers '()))
              ((center-line-p line)
               (multiple-value-bind (name id sc sp tc tp)
                   (parse-center line)
                 (when name
                   (setq current-name name
                         after-center-p t)
                   ;; Flush buffered callers as edges caller->current.
                   (dolist (c callers)
                     (push (list (first c) current-name (third c)) edges))
                   (setq callers '())
                   (setf (gethash id nodes)
                         (list id name sc sp tc tp)))))
              (after-center-p
               ;; Callee line: edge current->callee.
               (multiple-value-bind (other-name other-id cnt)
                   (parse-edge-line line)
                 (when other-name
                   (push (list current-name other-name cnt) edges)
                   (unless (gethash other-id nodes)
                     (setf (gethash other-id nodes)
                           (list other-id other-name 0 0.0 0 0.0))))))
              (t
               ;; Caller line (before center): buffer it.
               (multiple-value-bind (other-name other-id cnt)
                   (parse-edge-line line)
                 (declare (ignore other-id))
                 (when other-name
                   (push (list other-name nil cnt) callers))))))))
    (values (loop for v being the hash-value of nodes collect v)
            edges))))

;; ── Utilities ──

(defun strcat (&rest parts)
  (apply #'concatenate 'string (mapcar (lambda (p) (if (stringp p) p (princ-to-string p))) parts)))

(defun write-file (path content)
  (ensure-directories-exist *results-dir*)
  (with-open-file (s path :direction :output :if-exists :supersede
                    :if-does-not-exist :create)
    (write-string content s)))

;; ── Graphviz rendering ──

(defun sanitize-dot-id (name)
  "Turn a function name string into a safe dot node id."
  (cl-ppcre:regex-replace-all "[^A-Za-z0-9_]" name "_"))

(defun dot-escape (string)
  "Escape double-quotes and backslashes for use inside a dot string literal."
  (cl-ppcre:regex-replace-all "[\"\\\\]" string "\\\\\\\\&"))

(defun shorten-name (name &optional (max 40))
  (if (> (length name) max)
      (strcat (subseq name 0 (- max 3)) "...")
      name))

(defun emit-bar-chart (entries path)
  "Write a Graphviz horizontal bar chart of the top hot functions."
  (with-open-file (s path :direction :output :if-exists :supersede
                    :if-does-not-exist :create)
    (format s "digraph bars {~%")
    (format s "  graph [rankdir=LR, bgcolor=\"white\", fontname=\"Helvetica\"];~%")
    (format s "  node [shape=box, fontname=\"Helvetica\", fontsize=10, style=filled, fillcolor=\"#4C72B0\", fontcolor=white];~%")
    (format s "  edge [color=\"#888888\"];~%")
    (dolist (e (subseq entries 0 (min 15 (length entries))))
      (destructuring-bind (count pct total-pct name) e
        (declare (ignore count total-pct))
        (let ((label (dot-escape (format nil "~A  (~,1f% self)" (shorten-name name) pct)))
              (width (* 4.0 pct)))
          (format s "  \"~A\" [label=\"~A\", width=~F, fixedsize=true, height=0.4];~%"
                  (sanitize-dot-id name) label (max 0.8 width)))))
    ;; Invisible chain to keep vertical order.
    (let ((prev nil))
      (dolist (e (subseq entries 0 (min 15 (length entries))))
        (let ((nid (sanitize-dot-id (fourth e))))
          (when prev
            (format s "  \"~A\" -> \"~A\" [style=invis];~%" prev nid))
          (setf prev nid))))
    (format s "}~%")))

(defun emit-call-graph (nodes edges path &key (min-pct 1.0))
  "Write a Graphviz call graph dot file.  Nodes sized by self-samples,
edges labelled by sample count.  Only edges with >= MIN-PCT of total
samples are shown to keep the graph readable."
  (let ((total-samples (loop for n in nodes maximize (fifth n))))
    (with-open-file (s path :direction :output :if-exists :supersede
                      :if-does-not-exist :create)
      (format s "digraph callgraph {~%")
      (format s "  graph [bgcolor=\"white\", fontname=\"Helvetica\", overlap=prism, splines=true];~%")
      (format s "  node [shape=box, style=filled, fontname=\"Helvetica\", fontsize=9];~%")
      (format s "  edge [fontname=\"Helvetica\", fontsize=8, color=\"#555555\"];~%")
      ;; Nodes
      (dolist (n nodes)
        (destructuring-bind (id name self-c self-p total-c total-p) n
          (declare (ignore id total-c))
          (let* ((heat (min 1.0 (/ self-p 20.0)))
                 (r (floor (+ 255 (* (- 200 255) heat))))
                 (g (floor (+ 255 (* (- 60 255) heat))))
                 (b (floor (+ 255 (* (- 60 255) heat))))
                 (fill (format nil "#~2,'0X~2,'0X~2,'0X" r g b))
                 (fsz (+ 9 (floor (/ self-p 3))))
                 (label (dot-escape (format nil "~A\\nself ~,1f% / total ~,1f%"
                                             (shorten-name name 30) self-p total-p))))
            (format s "  \"~A\" [label=\"~A\", fillcolor=\"~A\", fontsize=~D];~%"
                    (sanitize-dot-id name) label fill fsz))))
      ;; Edges
      (dolist (e edges)
        (destructuring-bind (caller callee cnt) e
          (let ((pct (* 100.0 (/ cnt (max 1 total-samples)))))
            (when (>= pct min-pct)
              (format s "  \"~A\" -> \"~A\" [label=\"~D\"];~%"
                      (sanitize-dot-id caller) (sanitize-dot-id callee) cnt)))))
      (format s "}~%"))))

(defun render-dot (dot-path &optional (fmt "svg"))
  "Run graphviz dot to render DOT-PATH to FMT.  Returns output path."
  (let ((out (cl-ppcre:regex-replace-all "\\.[^.]+$" dot-path
                                          (strcat "." fmt))))
    (let ((cmd (format nil "dot -T~A -o ~A ~A 2>&1" fmt out dot-path)))
      (uiop:run-program cmd :output :string :ignore-error-status t))
    out))

;; ── Main ──

(defun main ()
  (ensure-directories-exist *results-dir*)
  (format t "~&Kairos profiling harness~&=======================~%")
  (force-output)

  ;; Build read DB (not profiled)
  (format t "~&Building read DB (~D entities)...~%" *entities*)
  (force-output)
  (defparameter *read-tx* (build-read-db *entities*))
  (defparameter *read-db* (kairos/transactor:transactor-db *read-tx*))
  (defparameter *read-schema* (kairos/transactor:transactor-schema *read-tx*))
  (format t "~&Read DB built.~%")
  (force-output)

  ;; Scenario 1: queries
  (multiple-value-bind (qflat qgraph)
      (run-scenario "query"
                    (lambda ()
                      (query-workload *read-db* *read-schema* *query-repeats*))
                    :max-samples 10000 :sample-interval 0.01)
    (let ((entries (parse-flat-report qflat)))
      (emit-bar-chart entries (strcat *results-dir* "query-bars.dot"))
      (render-dot (strcat *results-dir* "query-bars.dot"))
      (multiple-value-bind (nodes edges)
          (parse-graph-report qgraph)
        (emit-call-graph nodes edges (strcat *results-dir* "query-callgraph.dot")
                         :min-pct 1.0)
        (render-dot (strcat *results-dir* "query-callgraph.dot")))))

  ;; Scenario 2: writes
  (multiple-value-bind (wflat wgraph)
      (run-scenario "write"
                    (lambda () (write-workload *write-batch*))
                    :max-samples 8000 :sample-interval 0.005)
    (let ((entries (parse-flat-report wflat)))
      (emit-bar-chart entries (strcat *results-dir* "write-bars.dot"))
      (render-dot (strcat *results-dir* "write-bars.dot"))
      (multiple-value-bind (nodes edges)
          (parse-graph-report wgraph)
        (emit-call-graph nodes edges (strcat *results-dir* "write-callgraph.dot")
                         :min-pct 1.0)
        (render-dot (strcat *results-dir* "write-callgraph.dot")))))

  ;; Scenario 3: encrypted writes (crypto overhead on write path)
  (multiple-value-bind (ewflat ewgraph)
      (run-scenario "encrypted-write"
                    (lambda () (encrypted-write-workload *write-batch*))
                    :max-samples 8000 :sample-interval 0.005)
    (let ((entries (parse-flat-report ewflat)))
      (emit-bar-chart entries (strcat *results-dir* "encrypted-write-bars.dot"))
      (render-dot (strcat *results-dir* "encrypted-write-bars.dot"))
      (multiple-value-bind (nodes edges)
          (parse-graph-report ewgraph)
        (emit-call-graph nodes edges (strcat *results-dir* "encrypted-write-callgraph.dot")
                         :min-pct 1.0)
        (render-dot (strcat *results-dir* "encrypted-write-callgraph.dot")))))

  ;; Scenario 4: pure crypto (isolate crypto cost)
  (multiple-value-bind (cflat cgraph)
      (run-scenario "crypto"
                    (lambda () (crypto-workload 50000))
                    :max-samples 8000 :sample-interval 0.001)
    (let ((entries (parse-flat-report cflat)))
      (emit-bar-chart entries (strcat *results-dir* "crypto-bars.dot"))
      (render-dot (strcat *results-dir* "crypto-bars.dot"))
      (multiple-value-bind (nodes edges)
          (parse-graph-report cgraph)
        (emit-call-graph nodes edges (strcat *results-dir* "crypto-callgraph.dot")
                         :min-pct 1.0)
        (render-dot (strcat *results-dir* "crypto-callgraph.dot")))))

  (format t "~&~&All outputs in ~A~%" *results-dir*)
  (force-output))

(main)
