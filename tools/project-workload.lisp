;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; Measure an isolated task database, not the user's live Lisp image.

(push (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*))
      asdf:*central-registry*)
(ql:quickload :kairos :silent t)
(in-package #:kairos/transactor)

(defun now-us ()
  (multiple-value-bind (seconds micros) (sb-ext:get-time-of-day)
    (+ (* 1000000 seconds) micros)))

(defun task-workload (path)
  (let* ((schema (kairos:defschema
                   (:task/name :db.type/string :db.card/one)
                   (:task/status :db.type/string :db.card/one)
                   (:task/priority :db.type/integer :db.card/one)
                   (:task/project :db.type/ref :db.card/one)))
         (tx (kairos/checkpoint:make-transactor-with-checkpoint path :schema schema))
         (samples (make-array 500))
         (checkpoint (kairos/checkpoint:checkpoint-path path)))
    (assert (not (probe-file checkpoint)))
    (unwind-protect
         (progn
           (loop for start from 1 to 2000 by 100 do
             (transact tx (loop for i from start below (+ start 100) append
                            (list (kairos:make-datom i :task/name (format nil "Task ~D" i))
                                  (kairos:make-datom i :task/status "open")
                                  (kairos:make-datom i :task/priority (mod i 5))
                                  (kairos:make-datom i :task/project (+ 2001 (mod i 40)))))))
           (kairos/checkpoint:checkpoint-and-truncate tx)
           (sb-ext:gc :full t)
           (let* ((snapshot (transactor-db tx))
                  (allocated (sb-ext:get-bytes-consed))
                  (gc-start sb-ext:*gc-run-time*)
                  (readers
                    (loop repeat 4 collect
                      (bt:make-thread
                       (lambda ()
                         (loop repeat 10 do
                           (assert (= 2000 (length (view-lookup-value snapshot :task/status "open"))))
                           (assert (= 50 (length (view-lookup-ref snapshot 2001)))))
                         :ok)))))
             (dotimes (i (length samples))
               (let ((start (now-us)))
                 (transact tx (list (kairos:make-datom (1+ i) :task/status "done")))
                 (setf (aref samples i) (- (now-us) start))))
             (dolist (reader readers) (assert (eq :ok (bt:join-thread reader))))
             (sort samples #'<)
             (format t "GC trigger ~D bytes; write p50/p95/p99 ~D/~D/~D us; allocated ~D bytes; GC ~D us~%"
                     (sb-ext:bytes-consed-between-gcs)
                     (aref samples 249) (aref samples 474) (aref samples 494)
                     (- (sb-ext:get-bytes-consed) allocated) (- sb-ext:*gc-run-time* gc-start)))
           (kairos/storage/wal:wal-close (transactor-wal tx))
           (let ((start (now-us)))
             (setf tx (kairos/checkpoint:make-transactor-with-checkpoint path))
             (format t "Recovery ~D us; " (- (now-us) start)))
           (assert (= 520 (db-basis tx)))
           (assert (= 500 (length (view-lookup-value (transactor-db tx) :task/status "done"))))
           (sb-ext:gc :full t)
           (format t "whole image dynamic space used ~D bytes~%" (sb-kernel:dynamic-usage)))
      (kairos/storage/wal:wal-close (transactor-wal tx))
      (uiop:delete-file-if-exists checkpoint))))

(uiop:with-temporary-file (:pathname path :type "log")
  (task-workload path))
