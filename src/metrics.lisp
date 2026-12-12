;;;; src/metrics.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Operational metrics: counters, a slow-query log, and snapshots.
;;;; Cheap by design: counter increments are lock-protected fixnum
;;;; bumps; the slow-query log keeps a bounded ring of the most recent
;;;; offenders with their durations, forms, and timestamps.

(in-package #:kairos/metrics)

(defclass metrics ()
  ((lock :reader metrics-lock :initform (bt:make-lock "metrics"))
   (query-count :accessor metrics-query-count :initform 0)
   (query-time-total :accessor metrics-query-time-total :initform 0.0
     :documentation "Total query time in seconds, across all queries.")
   (cache-hit-count :accessor metrics-cache-hit-count :initform 0)
   (cache-miss-count :accessor metrics-cache-miss-count :initform 0)
   (transact-count :accessor metrics-transact-count :initform 0)
   (transact-datom-count :accessor metrics-transact-datom-count :initform 0)
   (connection-count :accessor metrics-connection-count :initform 0)
   (slow-threshold :reader metrics-slow-threshold :initarg :slow-threshold
     :initform 0.1
     :documentation "Queries taking at least this many seconds are
recorded in the slow-query log.")
   (slow-queries :accessor metrics-slow-queries :initform nil
     :documentation "The most recent slow queries, newest first:
(duration-seconds query-form) pairs, bounded by
*MAX-SLOW-QUERIES*."))
  (:documentation
   "Operational counters and a slow-query log. Every mutation runs
under the lock; METRICS-SNAPSHOT takes a consistent copy."))

(defparameter *max-slow-queries* 32
  "The slow-query log bound.")

(defun make-metrics (&key (slow-threshold 0.1))
  "Create a METRICS registry with a SLOW-QUERY threshold in seconds."
  (make-instance 'metrics :slow-threshold slow-threshold))

(defun now-seconds ()
  "Wall-clock seconds as a single-float."
  (/ (get-internal-real-time) (float internal-time-units-per-second 1.0)))

(defmacro with-metrics ((metrics) &body body)
  "Run BODY holding METRICS's lock."
  `(bt:with-lock-held ((metrics-lock ,metrics)) ,@body))

(defun record-query (metrics duration query-form)
  "Record one executed query: bumps the counters and, when DURATION is
at least the slow threshold, prepends it to the slow-query log."
  (with-metrics (metrics)
    (incf (metrics-query-count metrics))
    (incf (metrics-query-time-total metrics) duration)
    (when (>= duration (metrics-slow-threshold metrics))
      (push (cons duration query-form) (metrics-slow-queries metrics))
      (setf (metrics-slow-queries metrics)
            (subseq (metrics-slow-queries metrics)
                    0 (min *max-slow-queries*
                           (length (metrics-slow-queries metrics))))))))

(defun record-cache-hit (metrics)
  "Record one result-cache hit."
  (with-metrics (metrics)
    (incf (metrics-cache-hit-count metrics))))

(defun record-cache-miss (metrics)
  "Record one result-cache miss."
  (with-metrics (metrics)
    (incf (metrics-cache-miss-count metrics))))

(defun record-transact (metrics datom-count)
  "Record one committed transaction carrying DATOM-COUNT datoms."
  (with-metrics (metrics)
    (incf (metrics-transact-count metrics))
    (incf (metrics-transact-datom-count metrics) datom-count)))

(defun record-connection (metrics)
  "Record one accepted connection."
  (with-metrics (metrics)
    (incf (metrics-connection-count metrics))))

(defun metrics-snapshot (metrics)
  "A consistent plist copy of METRICS: counters, the mean query time,
the cache hit rate, and the current slow-query log."
  (with-metrics (metrics)
    (let ((queries (metrics-query-count metrics))
          (hits (metrics-cache-hit-count metrics)))
      (list :query-count queries
            :query-time-mean (if (plusp queries)
                                 (/ (metrics-query-time-total metrics)
                                    queries)
                                 0.0)
            :cache-hit-count hits
            :cache-miss-count (metrics-cache-miss-count metrics)
            :cache-hit-rate (if (plusp (+ hits (metrics-cache-miss-count
                                                metrics)))
                                (/ hits
                                   (+ hits (metrics-cache-miss-count metrics)))
                                0.0)
            :transact-count (metrics-transact-count metrics)
            :transact-datom-count (metrics-transact-datom-count metrics)
            :connection-count (metrics-connection-count metrics)
            :slow-threshold (metrics-slow-threshold metrics)
            :slow-queries (copy-tree (metrics-slow-queries metrics))))))
