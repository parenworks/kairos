;;;; tests/e2e.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; End-to-end integration tests: transact → query → time travel.

(in-package #:kairos/tests/e2e)

(def-suite :kairos/e2e
  :description "End-to-end integration tests."
  :in :kairos)

(in-suite :kairos/e2e)

(defun make-e2e-schema ()
  "Schema for E2E tests: people with names, ages, emails, and employer refs."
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

(defun make-e2e-db ()
  "Create a transactor with test data and return it."
  (let* ((schema (make-e2e-schema))
         (tx (kairos/transactor:make-transactor :schema schema)))
    ;; Companies
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 100 :company/name "Acme")))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 200 :company/name "Globex")))
    ;; People
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")
                                          (kairos/datom:make-datom 1 :person/age 30)
                                          (kairos/datom:make-datom 1 :person/email "alice@acme.com")
                                          (kairos/datom:make-datom 1 :person/employer 100)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 2 :person/name "Bob")
                                          (kairos/datom:make-datom 2 :person/age 25)
                                          (kairos/datom:make-datom 2 :person/email "bob@globex.com")
                                          (kairos/datom:make-datom 2 :person/employer 200)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 3 :person/name "Carol")
                                          (kairos/datom:make-datom 3 :person/age 35)
                                          (kairos/datom:make-datom 3 :person/employer 100)))
    tx))

;; ── Basic transact → query flow ──

(test e2e-transact-then-query-all
  "Transact data, then query all persons."
  (let ((tx (make-e2e-db)))
    (let ((rows (kairos/query/executor:execute-query
                 '(q :select (?name)
                    :where ((?p :person/name ?name)))
                 :db (kairos/transactor:transactor-db tx)
                 :schema (kairos/transactor:transactor-schema tx))))
      (is (= 3 (length rows)))
      (is-true (find "Alice" rows :test (lambda (s r)
                                          (string= s (cdr (assoc '?name r :test #'eq)))))))))

(test e2e-query-with-join
  "Query joining persons to their employer companies."
  (let ((tx (make-e2e-db)))
    (let ((rows (kairos/query/executor:execute-query
                 '(q :select (?name ?company)
                    :where ((?p :person/name ?name)
                            (?p :person/employer ?c)
                            (?c :company/name ?company)))
                 :db (kairos/transactor:transactor-db tx)
                 :schema (kairos/transactor:transactor-schema tx))))
      (is (= 3 (length rows)))
      (is-true (find-if (lambda (r)
                          (and (string= "Alice" (cdr (assoc '?name r :test #'eq)))
                               (string= "Acme" (cdr (assoc '?company r :test #'eq)))))
                        rows))
      (is-true (find-if (lambda (r)
                          (and (string= "Bob" (cdr (assoc '?name r :test #'eq)))
                               (string= "Globex" (cdr (assoc '?company r :test #'eq)))))
                        rows)))))

(test e2e-query-with-predicate
  "Query with a predicate filter (age > 28)."
  (let ((tx (make-e2e-db)))
    (let ((rows (kairos/query/executor:execute-query
                 '(q :select (?name ?age)
                    :where ((?p :person/name ?name)
                            (?p :person/age ?age)
                            (> ?age 28)))
                 :db (kairos/transactor:transactor-db tx)
                 :schema (kairos/transactor:transactor-schema tx))))
      (is (= 2 (length rows)))
      (is-true (find-if (lambda (r)
                          (string= "Alice" (cdr (assoc '?name r :test #'eq))))
                        rows))
      (is-true (find-if (lambda (r)
                          (string= "Carol" (cdr (assoc '?name r :test #'eq))))
                        rows))))

(test e2e-query-constant-entity
  "Query with a constant entity id."
  (let ((tx (make-e2e-db)))
    (let ((rows (kairos/query/executor:execute-query
                 '(q :select (?name ?age)
                    :where ((1 :person/name ?name)
                            (1 :person/age ?age)))
                 :db (kairos/transactor:transactor-db tx)
                 :schema (kairos/transactor:transactor-schema tx))))
      (is (= 1 (length rows)))
      (is (string= "Alice" (cdr (assoc '?name (first rows) :test #'eq)))))))

(test e2e-query-constant-attribute-value
  "Query by constant attribute and value (AVET lookup)."
  (let ((tx (make-e2e-db)))
    (let ((rows (kairos/query/executor:execute-query
                 '(q :select (?p ?name)
                    :where ((?p :person/name ?name)
                            (?p :person/email "alice@acme.com")))
                 :db (kairos/transactor:transactor-db tx)
                 :schema (kairos/transactor:transactor-schema tx))))
      (is (= 1 (length rows)))
      (is (string= "Alice" (cdr (assoc '?name (first rows) :test #'eq)))))))

;; ── Time travel ──

(test e2e-time-travel-as-of
  "DB-AS-OF sees only datoms up to a given transaction."
  (let ((tx (make-e2e-db)))
    (let ((db (kairos/transactor:transactor-db tx)))
      ;; tx 1: Acme, tx 2: Globex, tx 3: Alice, tx 4: Bob, tx 5: Carol
      (let ((db-at-3 (kairos/transactor:db-as-of db 3)))
        ;; At tx 3, only Acme and Alice exist
        (let ((alice (kairos/transactor:view-lookup-entity db-at-3 1)))
          (is (= 4 (length alice))  ; name, age, email, employer
          (is-true (find "Alice" alice :key #'kairos/datom:datom-v :test #'string=))))
        (let ((carol (kairos/transactor:view-lookup-entity db-at-3 3)))
          (is (null carol) "Carol should not exist at tx 3")))
      (let ((db-at-5 (kairos/transactor:db-as-of db 5)))
        (let ((carol (kairos/transactor:view-lookup-entity db-at-5 3)))
          (is-true carol "Carol should exist at tx 5"))))))

(test e2e-time-travel-since
  "DB-SINCE sees only datoms after a given transaction."
  (let ((tx (make-e2e-db)))
    (let ((db (kairos/transactor:transactor-db tx)))
      (let ((db-since-3 (kairos/transactor:db-since db 3)))
        ;; Since tx 3: Bob (tx 4) and Carol (tx 5) should be visible
        (let ((bob (kairos/transactor:view-lookup-entity db-since-3 2)))
          (is-true bob "Bob should be visible since tx 3"))
        (let ((alice (kairos/transactor:view-lookup-entity db-since-3 1)))
          (is (null alice) "Alice should NOT be visible since tx 3"))))))

(test e2e-time-travel-history
  "DB-HISTORY sees all versions of a datom."
  (let* ((schema (kairos/schema:make-schema
                  (make-instance 'kairos/schema:attribute
                                 :name :person/name :type kairos/schema:+type-string+
                                 :cardinality kairos/schema:+card-one+)))
         (tx (kairos/transactor:make-transactor :schema schema)))
    ;; Alice gets renamed
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alicia")))
    (let ((db (kairos/transactor:transactor-db tx)))
      (let ((hist (kairos/transactor:db-history db)))
        (let ((all-datoms (kairos/transactor:view-lookup-entity hist 1)))
          ;; Should see both the original "Alice" and the retraction + "Alicia"
          (is (>= (length all-datoms) 2))
          (is-true (find "Alice" all-datoms :key #'kairos/datom:datom-v :test #'string=))
          (is-true (find "Alicia" all-datoms :key #'kairos/datom:datom-v :test #'string=))))
      ;; Current db should only see "Alicia"
      (let ((current (kairos/transactor:view-lookup-entity db 1)))
        (is (= 1 (length current)))
        (is (string= "Alicia" (kairos/datom:datom-v (first current))))))))

;; ── Retraction flow ──

(test e2e-retract-then-query
  "Retracting a datom makes it invisible to current queries."
  (let* ((schema (kairos/schema:make-schema
                  (make-instance 'kairos/schema:attribute
                                 :name :person/name :type kairos/schema:+type-string+
                                 :cardinality kairos/schema:+card-one+)))
         (tx (kairos/transactor:make-transactor :schema schema)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 2 :person/name "Bob")))
    ;; Retract Alice's name
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice" 0 nil)))
    (let ((rows (kairos/query/executor:execute-query
                 '(q :select (?name)
                    :where ((?p :person/name ?name)))
                 :db (kairos/transactor:transactor-db tx)
                 :schema (kairos/transactor:transactor-schema tx))))
      (is (= 1 (length rows)))
      (is (string= "Bob" (cdr (assoc '?name (first rows) :test #'eq)))))))

;; ── Card-one implicit retraction ──

(test e2e-card-one-implicit-retraction
  "Asserting a new value for a :card-one attribute retracts the old."
  (let* ((schema (kairos/schema:make-schema
                  (make-instance 'kairos/schema:attribute
                                 :name :person/name :type kairos/schema:+type-string+
                                 :cardinality kairos/schema:+card-one+)))
         (tx (kairos/transactor:make-transactor :schema schema)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alicia")))
    (let ((db (kairos/transactor:transactor-db tx)))
      (let ((datoms (kairos/transactor:view-lookup-entity db 1)))
        (is (= 1 (length datoms))
            "Only one value should be current for :card-one")
        (is (string= "Alicia" (kairos/datom:datom-v (first datoms))))))))

;; ── WAL recovery end-to-end ──

(test e2e-wal-recovery
  "Transactions written to a WAL are recovered after reopen."
  (let ((path (merge-pathnames "test-e2e-wal.log" uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           ;; Phase 1: write transactions
           (let* ((schema (make-e2e-schema))
                  (wal (kairos/storage/wal:make-wal path))
                  (tx (kairos/transactor:make-transactor :schema schema)))
             (setf (slot-value tx 'kairos/transactor::wal) wal)
             (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
             (kairos/transactor:transact tx (list (kairos/datom:make-datom 2 :person/name "Bob")))
             (kairos/storage/wal:wal-close wal))
           ;; Phase 2: reopen and replay
           (let* ((schema (make-e2e-schema))
                  (wal (kairos/storage/wal:make-wal path))
                  (tx (kairos/transactor:make-transactor :schema schema)))
             (setf (slot-value tx 'kairos/transactor::wal) wal)
             (kairos/transactor:replay-wal tx)
             (let ((db (kairos/transactor:transactor-db tx)))
               (is (= 2 (kairos/transactor:db-latest-tx db)))
               (let ((alice (kairos/transactor:view-lookup-entity db 1)))
                 (is-true alice)
                 (is-true (find "Alice" alice :key #'kairos/datom:datom-v :test #'string=))))
             (kairos/storage/wal:wal-close wal)))
      (uiop:delete-file-if-exists path))))

;; ── Full API flow ──

(test e2e-full-api-flow
  "Complete flow: connect → define schema → transact → query → time travel → disconnect."
  (kairos/api:disconnect)
  (let ((schema (make-e2e-schema)))
    (unwind-protect
         (progn
           (kairos/api:connect "/tmp/test-e2e-full" :schema schema)
           ;; Transact
           (transact (list (kairos/datom:make-datom 1 :person/name "Alice")
                           (kairos/datom:make-datom 1 :person/age 30)
                           (kairos/datom:make-datom 1 :person/email "alice@acme.com")
                           (kairos/datom:make-datom 1 :person/employer 100)
                           (kairos/datom:make-datom 100 :company/name "Acme")))
           (transact (list (kairos/datom:make-datom 2 :person/name "Bob")
                           (kairos/datom:make-datom 2 :person/age 25)))
           ;; Query
           (let ((rows (q :select (?name ?age)
                       :where ((?p :person/name ?name)
                               (?p :person/age ?age)))))
             (is (= 2 (length rows))))
           ;; Query with join
           (let ((rows (q :select (?name ?company)
                       :where ((?p :person/name ?name)
                               (?p :person/employer ?c)
                               (?c :company/name ?company)))))
             (is (= 1 (length rows)))
             (is-true (find-if (lambda (r)
                                 (and (string= "Alice" (cdr (assoc '?name r :test #'eq)))
                                      (string= "Acme" (cdr (assoc '?company r :test #'eq)))))
                               rows))))
           ;; Entity lookup
           (let ((ent (kairos/api:entity 1)))
             (is (string= "Alice" (getf ent :person/name)))
             (is (= 30 (getf ent :person/age))))
           ;; Time travel: update name, check history
           (transact (list (kairos/datom:make-datom 1 :person/name "Alicia")))
           (let ((hist (kairos/api:db-history)))
             (let ((all-datoms (kairos/transactor:view-lookup-entity hist 1)))
               (is-true (find "Alice" all-datoms :key #'kairos/datom:datom-v :test #'string=))
               (is-true (find "Alicia" all-datoms :key #'kairos/datom:datom-v :test #'string=))))
           ;; Current state should show "Alicia"
           (let ((ent (kairos/api:entity 1)))
             (is (string= "Alicia" (getf ent :person/name))))
           ;; As-of query: tx 1 should see "Alice"
           (let ((old-db (kairos/api:db-as-of 1)))
             (let ((datoms (kairos/transactor:view-lookup-entity old-db 1)))
               (is-true (find "Alice" datoms :key #'kairos/datom:datom-v :test #'string=))
               (is-false (find "Alicia" datoms :key #'kairos/datom:datom-v :test #'string=)))))
      (kairos/api:disconnect))))
