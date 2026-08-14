;;;; tools/benchmark.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Comprehensive performance benchmark for Kairos.
;;;;
;;;; Measures:
;;;;   1. Write throughput (datoms/sec, transactions/sec)
;;;;   2. Read throughput (queries/sec, entity lookups/sec)
;;;;   3. Latency percentiles (p50, p95, p99) for single operations
;;;;   4. Scaling characteristics (100 → 100,000 entities)
;;;;
;;;; Usage:
;;;;   sbcl --non-interactive --load tools/benchmark.lisp
;;;;
;;;; Output: docs/benchmark-results.json (machine-readable)
;;;;         stdout (human-readable summary)

(require :asdf)
(push #p"./" asdf:*central-registry*)
(asdf:load-system :kairos)

(defpackage #:kairos/benchmark
  (:use #:cl)
  (:export #:run-all-benchmarks))

(in-package #:kairos/benchmark)

;; ── Timing utilities ──

(declaim (inline now-us))
(defun now-us ()
  "Return current time in microseconds."
  (floor (* (get-internal-real-time)
            (/ 1000000 internal-time-units-per-second))))

(defun percentile (sorted-values pct)
  "Return the PCT-th percentile of SORTED-VALUES (already sorted)."
  (let* ((n (length sorted-values))
         (idx (max 0 (min (1- n) (floor (* n pct) 100)))))
    (elt sorted-values idx)))

(defun format-us (us)
  "Format microseconds as a human-readable string."
  (cond
    ((< us 1000) (format nil "~D µs" us))
    ((< us 1000000) (format nil "~,1f ms" (/ us 1000.0)))
    (t (format nil "~,3f s" (/ us 1000000.0)))))

;; ── Schema setup ──

(defun make-bench-schema ()
  "Create a schema with realistic attributes for benchmarking."
  (let ((schema (kairos/schema:make-schema)))
    (kairos/schema:register-attribute schema
      (make-instance 'kairos/schema:attribute
        :name :person/name :type :db.type/string :cardinality :one))
    (kairos/schema:register-attribute schema
      (make-instance 'kairos/schema:attribute
        :name :person/age :type :db.type/integer :cardinality :one))
    (kairos/schema:register-attribute schema
      (make-instance 'kairos/schema:attribute
        :name :person/email :type :db.type/string :cardinality :one :unique t))
    (kairos/schema:register-attribute schema
      (make-instance 'kairos/schema:attribute
        :name :person/employer :type :db.type/ref :cardinality :one :indexed t))
    (kairos/schema:register-attribute schema
      (make-instance 'kairos/schema:attribute
        :name :person/salary :type :db.type/integer :cardinality :one))
    (kairos/schema:register-attribute schema
      (make-instance 'kairos/schema:attribute
        :name :person/active :type :db.type/boolean :cardinality :one))
    schema))

(defun make-entity-datoms (eid n-entities)
  "Create 6 datoms for entity EID."
  (list
   (kairos/datom:make-datom eid :person/name (format nil "Person-~D" eid))
   (kairos/datom:make-datom eid :person/age (mod (* eid 7) 90))
   (kairos/datom:make-datom eid :person/email (format nil "person-~D@example.com" eid))
   (kairos/datom:make-datom eid :person/employer (mod eid (max 1 (floor n-entities 10))))
   (kairos/datom:make-datom eid :person/salary (+ 30000 (mod (* eid 13) 70000)))
   (kairos/datom:make-datom eid :person/active (evenp eid))))

;; ── Benchmark: Write throughput ──

(defun bench-write-throughput (n-entities)
  "Measure write throughput: insert N-ENTITIES one at a time.
Returns a plist with :datoms/sec, :txns/sec, :total-time-s."
  (let* ((schema (make-bench-schema))
         (tx (kairos/transactor:make-transactor :schema schema))
         (datoms-per-entity 6)
         (start (now-us)))
    (dotimes (i n-entities)
      (kairos/transactor:transact tx (make-entity-datoms i n-entities)))
    (let* ((elapsed-us (- (now-us) start))
           (elapsed-s (max (/ elapsed-us 1000000.0) 0.000001))
           (total-datoms (* n-entities datoms-per-entity)))
      (list :n-entities n-entities
            :total-datoms total-datoms
            :total-time-s elapsed-s
            :datoms-per-second (/ total-datoms elapsed-s)
            :txns-per-second (/ n-entities elapsed-s)))))

(defun bench-bulk-write (n-entities)
  "Measure bulk write throughput: insert all N-ENTITIES in one transaction."
  (let* ((schema (make-bench-schema))
         (tx (kairos/transactor:make-transactor :schema schema))
         (all-datoms (loop for i below n-entities
                          append (make-entity-datoms i n-entities)))
         (start (now-us)))
    (kairos/transactor:transact tx all-datoms)
    (let* ((elapsed-us (- (now-us) start))
           (elapsed-s (max (/ elapsed-us 1000000.0) 0.000001))
           (total-datoms (length all-datoms)))
      (list :n-entities n-entities
            :total-datoms total-datoms
            :total-time-s elapsed-s
            :datoms-per-second (/ total-datoms elapsed-s)))))

;; ── Benchmark: Read latency percentiles ──

(defun bench-read-latency (n-entities n-samples)
  "Measure per-operation latency for entity lookups.
Returns percentiles in microseconds.  Batches 100 lookups per sample
to get sub-microsecond resolution."
  (let* ((schema (make-bench-schema))
         (tx (kairos/transactor:make-transactor :schema schema))
         (all-datoms (loop for i below n-entities
                          append (make-entity-datoms i n-entities))))
    (kairos/transactor:transact tx all-datoms)
    (let ((db (kairos/transactor:transactor-db tx)))
      ;; Warm up
      (dotimes (i 100)
        (kairos/transactor:view-lookup-entity db (random n-entities)))
      ;; Measure: batch 10000 lookups per sample for sub-µs resolution
      (let ((batch-size 10000)
            (latencies (make-array n-samples)))
        (dotimes (i n-samples)
          (let ((t0 (now-us)))
            (dotimes (j batch-size)
              (kairos/transactor:view-lookup-entity db (random n-entities)))
            (setf (aref latencies i) (floor (- (now-us) t0) batch-size))))
        (let ((sorted (sort (copy-seq latencies) #'<)))
          (list :n-entities n-entities
                :n-samples n-samples
                :p50 (percentile sorted 50)
                :p95 (percentile sorted 95)
                :p99 (percentile sorted 99)
                :min (aref sorted 0)
                :max (aref sorted (1- n-samples))
                :mean (floor (reduce #'+ sorted) n-samples)))))))

(defun bench-query-latency (n-entities n-samples)
  "Measure per-operation latency for Datalog queries.
Runs simple single-clause queries like (?e :person/name ?name)."
  (let* ((schema (make-bench-schema))
         (tx (kairos/transactor:make-transactor :schema schema))
         (all-datoms (loop for i below n-entities
                          append (make-entity-datoms i n-entities))))
    (kairos/transactor:transact tx all-datoms)
    (let ((db (kairos/transactor:transactor-db tx)))
      ;; Warm up
      (dotimes (i 20)
        (kairos/query/executor:execute-query
         '(q :select (?name)
             :where ((?e :person/name ?name)))
         :db db :schema schema))
      ;; Measure
      (let ((latencies (make-array n-samples)))
        (dotimes (i n-samples)
          (let ((t0 (now-us)))
            (kairos/query/executor:execute-query
             '(q :select (?name)
                 :where ((?e :person/name ?name)))
             :db db :schema schema)
            (setf (aref latencies i) (- (now-us) t0))))
        (let ((sorted (sort (copy-seq latencies) #'<)))
          (list :n-entities n-entities
                :n-samples n-samples
                :p50 (percentile sorted 50)
                :p95 (percentile sorted 95)
                :p99 (percentile sorted 99)
                :min (aref sorted 0)
                :max (aref sorted (1- n-samples))
                :mean (floor (reduce #'+ sorted) n-samples)))))))

;; ── Benchmark: Read throughput ──

(defun bench-read-throughput (n-entities n-iterations)
  "Measure read throughput: how many entity lookups per second."
  (let* ((schema (make-bench-schema))
         (tx (kairos/transactor:make-transactor :schema schema))
         (all-datoms (loop for i below n-entities
                          append (make-entity-datoms i n-entities))))
    (kairos/transactor:transact tx all-datoms)
    (let ((db (kairos/transactor:transactor-db tx)))
      ;; Warm up
      (dotimes (i 100)
        (kairos/transactor:view-lookup-entity db (random n-entities)))
      ;; Measure
      (let* ((ops-per-iter (* n-entities 4))  ; 4 lookups per entity
             (total-ops (* ops-per-iter n-iterations))
             (start (now-us)))
        (dotimes (iter n-iterations)
          (dotimes (e n-entities)
            (kairos/transactor:view-lookup-entity db e)
            (kairos/transactor:view-lookup-entity db e)
            (kairos/transactor:view-lookup-entity db e)
            (kairos/transactor:view-lookup-entity db e)))
        (let* ((elapsed-us (- (now-us) start))
               (elapsed-s (max (/ elapsed-us 1000000.0) 0.000001)))
          (list :n-entities n-entities
                :n-iterations n-iterations
                :total-ops total-ops
                :total-time-s elapsed-s
                :ops-per-second (/ total-ops elapsed-s)))))))

;; ── Benchmark: Scaling ──

(defun bench-scaling ()
  "Run read and write benchmarks at multiple scales."
  (let ((scales '(100 1000 10000 50000))
        (results '()))
    (dolist (n scales)
      (format t "~&  Scale ~D entities..." n)
      (let* ((write-result (bench-write-throughput n))
             (bulk-result (bench-bulk-write n))
             (read-result (bench-read-throughput n 3))
             (latency-result (bench-read-latency n 1000)))
        (push (list :scale n
                    :write write-result
                    :bulk-write bulk-result
                    :read read-result
                    :latency latency-result)
              results)
        (format t " done (write ~,0f d/s, read ~,0f ops/s, p50 ~A)"
                (getf write-result :datoms-per-second)
                (getf read-result :ops-per-second)
                (format-us (getf latency-result :p50)))))
    (nreverse results)))

;; ── Benchmark: Query patterns ──

(defun bench-query-patterns (n-entities)
  "Benchmark different query patterns:
  - Entity lookup by ID (EAVT index)
  - Attribute scan (AEVT index)
  - Value lookup (AVET index)
  - Reverse lookup (VAET index)
  - Datalog query (full query executor)"
  (let* ((schema (make-bench-schema))
         (tx (kairos/transactor:make-transactor :schema schema))
         (all-datoms (loop for i below n-entities
                          append (make-entity-datoms i n-entities))))
    (kairos/transactor:transact tx all-datoms)
    (let ((db (kairos/transactor:transactor-db tx)))
      ;; Warm up
      (dotimes (i 100)
        (kairos/transactor:view-lookup-entity db (random n-entities)))
      (let ((n-samples 500)
            (results '()))
        ;; Entity lookup by ID (batch for resolution)
        (let ((batch-size 10000)
              (latencies (make-array n-samples)))
          (dotimes (i n-samples)
            (let ((t0 (now-us)))
              (dotimes (j batch-size)
                (kairos/transactor:view-lookup-entity db (random n-entities)))
              (setf (aref latencies i) (floor (- (now-us) t0) batch-size))))
          (let ((sorted (sort (copy-seq latencies) #'<)))
            (push (list :pattern "Entity by ID (EAVT)"
                        :p50 (percentile sorted 50)
                        :p95 (percentile sorted 95)
                        :p99 (percentile sorted 99))
                  results)))
        ;; Attribute scan
        (let ((latencies (make-array n-samples)))
          (dotimes (i n-samples)
            (let ((t0 (now-us)))
              (kairos/transactor:view-lookup-attribute db :person/name)
              (setf (aref latencies i) (- (now-us) t0))))
          (let ((sorted (sort (copy-seq latencies) #'<)))
            (push (list :pattern "Attribute scan (AEVT)"
                        :p50 (percentile sorted 50)
                        :p95 (percentile sorted 95)
                        :p99 (percentile sorted 99))
                  results)))
        ;; Value lookup (AVET) (batch for resolution)
        (let ((batch-size 10000)
              (latencies (make-array n-samples)))
          (dotimes (i n-samples)
            (let ((t0 (now-us)))
              (dotimes (j batch-size)
                (let* ((eid (random n-entities))
                       (name (format nil "Person-~D" eid)))
                  (kairos/transactor:view-lookup-value db :person/name name)))
              (setf (aref latencies i) (floor (- (now-us) t0) batch-size))))
          (let ((sorted (sort (copy-seq latencies) #'<)))
            (push (list :pattern "Value lookup (AVET)"
                        :p50 (percentile sorted 50)
                        :p95 (percentile sorted 95)
                        :p99 (percentile sorted 99))
                  results)))
        ;; Datalog: single-clause query
        (let ((latencies (make-array n-samples)))
          (dotimes (i n-samples)
            (let ((t0 (now-us)))
              (kairos/query/executor:execute-query
               '(q :select (?name ?age)
                   :where ((?e :person/name ?name)
                           (?e :person/age ?age)))
               :db db :schema schema)
              (setf (aref latencies i) (- (now-us) t0))))
          (let ((sorted (sort (copy-seq latencies) #'<)))
            (push (list :pattern "Datalog: 2-clause join"
                        :p50 (percentile sorted 50)
                        :p95 (percentile sorted 95)
                        :p99 (percentile sorted 99))
                  results)))
        ;; Datalog: 3-clause join with filter via where
        (let ((latencies (make-array 200)))
          (dotimes (i 200)
            (let ((t0 (now-us)))
              (kairos/query/executor:execute-query
               '(q :select (?name ?age)
                   :where ((?e :person/name ?name)
                           (?e :person/age ?age)
                           (?e :person/active t)))
               :db db :schema schema)
              (setf (aref latencies i) (- (now-us) t0))))
          (let ((sorted (sort (copy-seq latencies) #'<)))
            (push (list :pattern "Datalog: 3-clause join"
                        :p50 (percentile sorted 50)
                        :p95 (percentile sorted 95)
                        :p99 (percentile sorted 99))
                  results)))
        (nreverse results)))))

;; ── Main entry point ──

(defun run-all-benchmarks ()
  "Run all benchmarks and print results."
  (format t "~&========================================~%")
  (format t "~&Kairos Performance Benchmark~%")
  (format t "~&========================================~%")
  (format t "~&SBCL ~A on ~A~%"
          (lisp-implementation-version)
          (machine-instance))
  (format t "~&")

  ;; ── Query patterns (10K entities) ──
  (format t "~&=== Query Pattern Latency (10,000 entities) ===~%")
  (let ((patterns (bench-query-patterns 10000)))
    (dolist (p patterns)
      (format t "~&  ~30A p50=~8A  p95=~8A  p99=~8A~%"
              (getf p :pattern)
              (format-us (getf p :p50))
              (format-us (getf p :p95))
              (format-us (getf p :p99)))))
  (format t "~&")

  ;; ── Scaling ──
  (format t "~&=== Scaling: Write & Read Throughput ===~%")
  (let ((scaling (bench-scaling)))
    (format t "~&")
    (format t "~&  ~6A | ~30A | ~30A | ~20A~%"
            "Scale" "Write (datoms/s)" "Bulk Write (datoms/s)" "Read (ops/s)")
    (format t "~&  ~6A-+~30A-+~30A-+~20A~%"
            (make-string 6 :initial-element #\-)
            (make-string 30 :initial-element #\-)
            (make-string 30 :initial-element #\-)
            (make-string 20 :initial-element #\-))
    (dolist (s scaling)
      (let ((w (getf s :write))
            (bw (getf s :bulk-write))
            (r (getf s :read))
            (lat (getf s :latency)))
        (format t "~&  ~6D | ~30,0F | ~30,0F | ~20,0F~%"
                (getf s :scale)
                (getf w :datoms-per-second)
                (getf bw :datoms-per-second)
                (getf r :ops-per-second))
        (format t "~&  ~6A | p50=~8A p95=~8A p99=~8A~%"
                "lat"
                (format-us (getf lat :p50))
                (format-us (getf lat :p95))
                (format-us (getf lat :p99)))))
    ;; Save scaling data as JSON-like plist for chart generation
    (with-open-file (f "docs/benchmark-results.sexp"
                       :direction :output
                       :if-exists :supersede)
      (with-standard-io-syntax
        (let ((*print-pretty* t)
              (*print-readably* t))
          (print scaling f)))))
  (format t "~&")

  ;; ── Query latency at 10K ──
  (format t "~&=== Datalog Query Latency (10,000 entities, 1000 samples) ===~%")
  (let ((ql (bench-query-latency 10000 1000)))
    (format t "~&  p50=~A  p95=~A  p99=~A  min=~A  max=~A  mean=~A~%"
            (format-us (getf ql :p50))
            (format-us (getf ql :p95))
            (format-us (getf ql :p99))
            (format-us (getf ql :min))
            (format-us (getf ql :max))
            (format-us (getf ql :mean))))
  (format t "~&")

  (format t "~&========================================~%")
  (format t "~&Benchmark complete.~%")
  (format t "~&========================================~%"))

;; Run it
(run-all-benchmarks)
