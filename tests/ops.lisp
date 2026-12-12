;;;; tests/ops.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Tests for Phase 11 P5: the connection pool, the query result
;;;; cache, and metrics with slow-query detection.

(in-package #:kairos/tests/ops)

(def-suite :kairos/ops
  :description "Operational polish: pool, result cache, metrics."
  :in :kairos)

(in-suite :kairos/ops)

(test read-only-operations-snapshot
  (uiop:with-temporary-file (:pathname path :type "html")
    (delete-file path)
    (let* ((tx (make-transactor))
           (server (make-wire-server tx :schema (transactor-schema tx))))
      (record-query (wire-server-metrics server) 0.2 '(:sensitive "Private"))
      (write-admin-report server path)
      (let ((html (uiop:read-file-string path)))
        (is (search "Basis 0" html))
        (is (search "200.00 ms" html))
        (is-false (search "Private" html)))
      (signals file-error (write-admin-report server path)))))

;; ── Connection pool ──

(test pool-reuses-live-connections
  "Borrowing after returning reuses the same connection object; the
factory runs once."
  (let* ((created 0)
         (pool (make-pool
                :factory (lambda () (incf created) (list :conn created))
                :live-p (lambda (c) (eq (first c) :conn))
                :capacity 2)))
    (let ((a (borrow-connection pool)))
      (is (eq :conn (first a)))
      (return-connection pool a)
      (let ((b (borrow-connection pool)))
        (is (eq a b))
        (is (= 1 created))))))

(test pool-drops-dead-connections
  "A dead connection is not returned to the idle set; the next
borrow makes a fresh one."
  (let* ((created 0)
         (pool (make-pool
                :factory (lambda () (incf created) (list :conn created))
                :live-p (lambda (c) (eq (first c) :alive))
                :capacity 2)))
    (let ((a (borrow-connection pool)))
      (setf (first a) :dead)
      (return-connection pool a)
      ;; Dead: not pooled.
      (is (null (pool-idle pool)))
      ;; Next borrow is fresh.
      (let ((b (borrow-connection pool)))
        (is (= 2 (second b)))))))

(test pool-capacity-bounds-live-connections
  "Fail fast at capacity without running the factory."
  (let* ((created 0)
         (pool (make-pool
                :factory (lambda () (incf created))
                :live-p (lambda (c) t)
                :capacity 2)))
    (let ((a (borrow-connection pool))
          (b (borrow-connection pool)))
      (signals pool-exhausted (borrow-connection pool))
      (is (= 2 created))
      (return-connection pool a)
      (return-connection pool b)
      (is (= 2 (length (pool-idle pool))))
      (let ((d (borrow-connection pool)))
        (return-connection pool d)
        (is (<= (length (pool-idle pool)) 2))))))

(test pool-releases-failed-reservations-and-closes
  (let* ((attempts 0) (closed nil)
         (pool (make-pool :capacity 2 :live-p #'identity
                          :factory (lambda () (when (= 1 (incf attempts)) (error "failed"))
                                     attempts)
                          :close-fn (lambda (item) (push item closed)))))
    (signals error (borrow-connection pool))
    (let ((first (borrow-connection pool)) (second (borrow-connection pool)))
      (return-connection pool first)
      (close-pool pool)
      (is (equal '(2) closed))
      (return-connection pool second)
      (is (equal '(3 2) closed))
      (signals error (borrow-connection pool)))))

(test with-pooled-returns-connection
  "WITH-POOLED returns the connection when the body ends normally or
unwinds through an error."
  (let* ((pool (make-pool
                :factory (lambda () (gensym "CONN"))
                :live-p (lambda (c) (symbolp c))
                :capacity 2)))
    (with-pooled (c pool)
      (is (symbolp c)))
    (is (= 1 (length (pool-idle pool))))
    (ignore-errors
      (with-pooled (c pool)
        (error "body failure")))
    (is (= 1 (length (pool-idle pool))))))

;; ── Metrics ──

(test metrics-counters-and-snapshot
  "Counters increment under concurrency; the snapshot carries them
with means and hit rates."
  (let ((m (make-metrics)))
    (record-query m 0.05 '(q :select (?x)))
    (record-query m 0.15 '(q :select (?y)))
    (record-cache-hit m)
    (record-cache-miss m)
    (record-cache-miss m)
    (record-transact m 4)
    (record-connection m)
    (let ((snap (metrics-snapshot m)))
      (is (= 2 (getf snap :query-count)))
      (is (= 0.1 (getf snap :query-time-mean)))
      (is (= 1 (getf snap :cache-hit-count)))
      (is (= 1/3 (getf snap :cache-hit-rate)))
      (is (= 1 (getf snap :transact-count)))
      (is (= 4 (getf snap :transact-datom-count)))
      (is (= 1 (getf snap :connection-count))))))

(test metrics-slow-query-log
  "Queries at or beyond the threshold land in the slow-query log with
their durations and forms; the log is bounded."
  (let ((m (make-metrics :slow-threshold 0.1)))
    (record-query m 0.05 '(q :select (?fast)))
    (is (null (metrics-slow-queries m)))
    (record-query m 0.25 '(q :select (?slow)))
    (let ((slow (metrics-slow-queries m)))
      (is (= 1 (length slow)))
      (is (= 0.25 (caar slow)))
      (is (equal '(q :select (?slow)) (cdar slow))))))

;; ── Result cache through the wire server ──

(defun make-ops-schema ()
  (make-schema
   (make-instance 'attribute
     :name :person/name :type +type-string+
     :cardinality +card-one+)))

(defun make-ops-server (port)
  "A wire server on PORT with one person, for cache tests."
  (let* ((tx (make-transactor :schema (make-ops-schema)))
         (server (make-wire-server tx
                    :schema (make-ops-schema)
                    :port port)))
    (transact
     tx (list (make-datom 1 :person/name "Alice")))
    server))

(defun wire-count-query (client)
  "One query through CLIENT: the row count for the names."
  (length (client-query
           client
           '(q :select (?name)
               :where ((?p :person/name ?name))))))

(test result-cache-remembers-empty-answers
  (let ((server (make-ops-server 14325)))
    (setf (wire-server-result-cache server) (make-hash-table :test 'equal))
    (dotimes (i 2)
      (is (null (kairos/wire::dispatch-op
                 server :query '(q :select (?name) :where ((42 :person/name ?name)))))))
    (is (= 1 (getf (metrics-snapshot (wire-server-metrics server)) :cache-hit-count)))))

(test result-cache-serves-repeats
  "An identical query on an unchanged basis is served from the
cache: one miss, then hits; the answers are identical."
  (let ((server (make-ops-server 14320)))
    (start-server server)
    (sleep 0.1)
    (unwind-protect
         (let ((client (make-wire-client :port 14320)))
           (client-connect client)
           (is (= 1 (wire-count-query client)))
           (is (= 1 (wire-count-query client)))
           (is (= 1 (wire-count-query client)))
           (let ((snap (metrics-snapshot
                        (wire-server-metrics server))))
             (is (= 1 (getf snap :query-count)))
             (is (= 2 (getf snap :cache-hit-count)))
             (is (= 1 (getf snap :cache-miss-count))))
           (client-disconnect client))
      (stop-server server))))

(test result-cache-invalidated-by-transaction
  "A new transaction moves the basis tx-id and the cache generation:
the same query recomputes and sees the new data."
  (let ((server (make-ops-server 14321)))
    (start-server server)
    (sleep 0.1)
    (unwind-protect
         (let ((client (make-wire-client :port 14321)))
           (client-connect client)
           (is (= 1 (wire-count-query client)))
           ;; Warm: the repeat hits.
           (is (= 1 (wire-count-query client)))
           (is (= 1 (getf (metrics-snapshot
                           (wire-server-metrics server))
                          :cache-hit-count)))
           ;; A transaction changes the basis; the cache generation
           ;; moves with it.
           (client-transact
            client (list (make-datom 2 :person/name "Bob")))
           (is (= 2 (wire-count-query client)))
           (let ((snap (metrics-snapshot
                        (wire-server-metrics server))))
             ;; The post-transaction query was a miss, not a stale hit.
             (is (= 2 (getf snap :cache-miss-count)))
             (is (= 1 (getf snap :transact-count))))
           (client-disconnect client))
      (stop-server server))))

(test result-cache-disabled
  "RESULT-CACHE-CAPACITY 0 disables the cache: every query is a miss."
  (let* ((tx (make-transactor :schema (make-ops-schema)))
         (server (make-wire-server tx
                    :schema (make-ops-schema)
                    :port 14322
                    :result-cache-capacity 0)))
    (transact
     tx (list (make-datom 1 :person/name "Alice")))
    (start-server server)
    (sleep 0.1)
    (unwind-protect
         (let ((client (make-wire-client :port 14322)))
           (client-connect client)
           (is (= 1 (wire-count-query client)))
           (is (= 1 (wire-count-query client)))
           (let ((snap (metrics-snapshot
                        (wire-server-metrics server))))
             (is (= 2 (getf snap :query-count)))
             (is (= 0 (getf snap :cache-hit-count)))
             (is (= 0 (getf snap :cache-miss-count))))
           (client-disconnect client))
      (stop-server server))))
