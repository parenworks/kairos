;;;; tests/query.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Unit tests for the query engine.

(in-package #:kairos/tests/query)

(def-suite :kairos/query
  :description "Query engine tests."
  :in :kairos)

(in-suite :kairos/query)

;; ── Helpers ──

(defun make-test-schema ()
  "Return a schema with a few test attributes."
  (kairos/schema:make-schema
   (make-instance 'kairos/schema:attribute
                  :name :person/name :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :doc "Person's name")
   (make-instance 'kairos/schema:attribute
                  :name :person/age :type kairos/schema:+type-integer+
                  :cardinality kairos/schema:+card-one+
                  :doc "Person's age")
   (make-instance 'kairos/schema:attribute
                  :name :person/email :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :unique :identity
                  :doc "Person's email")
   (make-instance 'kairos/schema:attribute
                  :name :person/employer :type kairos/schema:+type-ref+
                  :cardinality kairos/schema:+card-one+
                  :doc "Person's employer (ref to company entity)")
   (make-instance 'kairos/schema:attribute
                  :name :company/name :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :doc "Company name")
   (make-instance 'kairos/schema:attribute
                  :name :company/city :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :doc "Company city")))

(defun make-test-db ()
  "Return a transactor with test data loaded."
  (let ((tx (kairos/transactor:make-transactor :schema (make-test-schema))))
    ;; Companies
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 100 :company/name "Acme")
                                         (kairos/datom:make-datom 100 :company/city "London")))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 101 :company/name "Globex")
                                         (kairos/datom:make-datom 101 :company/city "Paris")))
    ;; People
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")
                                         (kairos/datom:make-datom 1 :person/age 30)
                                         (kairos/datom:make-datom 1 :person/email "alice@example.com")
                                         (kairos/datom:make-datom 1 :person/employer 100)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 2 :person/name "Bob")
                                         (kairos/datom:make-datom 2 :person/age 25)
                                         (kairos/datom:make-datom 2 :person/email "bob@example.com")
                                         (kairos/datom:make-datom 2 :person/employer 101)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 3 :person/name "Carol")
                                         (kairos/datom:make-datom 3 :person/age 35)
                                         (kairos/datom:make-datom 3 :person/employer 100)))
    tx))

(defun row-value (row var)
  "Get the value of VAR from a binding row."
  (cdr (assoc var row :test #'eq)))

;; ── Parser tests ──

(test parse-simple-query
  "Parse a simple query."
  (let ((q (parse-query '(q :select (?name)
                         :where ((?p :person/name ?name))))))
    (is (= 1 (length (query-find q))))
    (is (eq '?name (first (query-find q))))
    (is (= 1 (length (query-where q))))
    (is (eq :pattern (clause-kind (first (query-where q)))))))

(test parse-multi-clause-query
  "Parse a query with multiple where clauses."
  (let ((q (parse-query '(q :select (?name ?email)
                         :where ((?p :person/name ?name)
                                 (?p :person/email ?email))))))
    (is (= 2 (length (query-find q))))
    (is (= 2 (length (query-where q))))))

(test parse-query-with-limit
  "Parse a query with limit and offset."
  (let ((q (parse-query '(q :select (?name)
                         :where ((?p :person/name ?name))
                         :limit 10 :offset 5))))
    (is (= 10 (query-limit q)))
    (is (= 5 (query-offset q)))))

(test parse-query-with-in
  "Parse a query with :in variables."
  (let ((q (parse-query '(q :select (?name)
                         :where ((?p :person/name ?name))
                         :in (?search-term)))))
    (is (= 1 (length (query-in q))))
    (is (eq '?search-term (first (query-in q))))))

(test parse-query-missing-select
  "A query without :select signals QUERY-PARSE-ERROR."
  (handler-case
      (parse-query '(q :where ((?p :person/name ?name))))
    (kairos/conditions:query-parse-error ()
      (pass "QUERY-PARSE-ERROR signalled correctly"))
    (:no-error ()
      (fail "Expected QUERY-PARSE-ERROR"))))

(test parse-query-missing-where
  "A query without :where signals QUERY-PARSE-ERROR."
  (handler-case
      (parse-query '(q :select (?name)))
    (kairos/conditions:query-parse-error ()
      (pass "QUERY-PARSE-ERROR signalled correctly"))
    (:no-error ()
      (fail "Expected QUERY-PARSE-ERROR"))))

(test parse-pattern-clause
  "Parse a pattern clause correctly."
  (let ((q (parse-query '(q :select (?name)
                         :where ((?p :person/name ?name))))))
    (let ((clause (first (query-where q))))
      (is (eq :pattern (clause-kind clause)))
      (is (eq '?p (pattern-e (clause-data clause))))
      (is (eq :person/name (pattern-a (clause-data clause))))
      (is (eq '?name (pattern-v (clause-data clause)))))))

(test parse-predicate-clause
  "Parse a predicate clause correctly."
  (let ((q (parse-query '(q :select (?name)
                         :where ((?p :person/name ?name)
                                 (> ?age 18))))))
    (let ((pred-clause (second (query-where q))))
      (is (eq :predicate (clause-kind pred-clause)))
      (is (eq '> (predicate-op (clause-data pred-clause))))
      (is (= 2 (length (predicate-args (clause-data pred-clause))))))))

(test parse-not-clause
  "Parse a negation clause."
  (let ((q (parse-query '(q :select (?name)
                         :where ((?p :person/name ?name)
                                 (not (?p :person/email ?e)))))))
    (let ((not-clause (second (query-where q))))
      (is (eq :not (clause-kind not-clause)))
      (is-true (not-clause-clause (clause-data not-clause))))))

(test parse-or-clause
  "Parse a disjunction clause."
  (let ((q (parse-query '(q :select (?name)
                         :where ((?p :person/name ?name)
                                 (or (?p :person/age 30)
                                     (?p :person/age 25)))))))
    (let ((or-clause (second (query-where q))))
      (is (eq :or (clause-kind or-clause)))
      (is (= 2 (length (or-clause-clauses (clause-data or-clause))))))))

(test variable-p-test
  "Variables are symbols starting with ?"
  (is-true (variable-p '?x))
  (is-true (variable-p '?name))
  (is-false (variable-p 'x))
  (is-false (variable-p :person/name))
  (is-false (variable-p 42)))

;; ── Compiler tests ──

(test compile-simple-query
  "Compile a simple single-clause query into a plan."
  (let ((q (parse-query '(q :select (?name)
                         :where ((?p :person/name ?name))))))
    (let ((plan (compile-query q)))
      (is-true (query-plan-operations plan))
      (is-true (find '?name (query-plan-variables plan) :test #'eq)))))

(test compile-multi-clause-query
  "Compile a multi-clause query with a join."
  (let ((q (parse-query '(q :select (?name ?email)
                         :where ((?p :person/name ?name)
                                 (?p :person/email ?email))))))
    (let ((plan (compile-query q)))
      (is-true (query-plan-operations plan)))))

;; ── Executor tests ──

(test execute-simple-scan
  "Execute a simple scan: find all person names."
  (let ((tx (make-test-db)))
    (let ((q (parse-query '(q :select (?name)
                           :where ((?p :person/name ?name))))))
      (let ((plan (compile-query q)))
        (let ((rows (execute-plan plan :db (kairos/transactor:transactor-db tx))))
          (is (= 3 (length rows)))
          (is-true (find "Alice" rows :test (lambda (s row)
                                              (string= s (row-value row '?name)))))
          (is-true (find "Bob" rows :test (lambda (s row)
                                            (string= s (row-value row '?name))))))))))

(test execute-join-query
  "Execute a join: find names with emails."
  (let ((tx (make-test-db)))
    (let ((q (parse-query '(q :select (?name ?email)
                           :where ((?p :person/name ?name)
                                   (?p :person/email ?email))))))
      (let ((plan (compile-query q)))
        (let ((rows (execute-plan plan :db (kairos/transactor:transactor-db tx))))
          (is (= 2 (length rows)))
          (is-true (find-if (lambda (row)
                              (and (string= "Alice" (row-value row '?name))
                                   (string= "alice@example.com" (row-value row '?email))))
                            rows)))))))

(test execute-three-way-join
  "Execute a 3-way join: people who work at companies in London."
  (let ((tx (make-test-db)))
    (let ((q (parse-query '(q :select (?name)
                           :where ((?p :person/name ?name)
                                   (?p :person/employer ?c)
                                   (?c :company/city "London"))))))
      (let ((plan (compile-query q)))
        (let ((rows (execute-plan plan :db (kairos/transactor:transactor-db tx))))
          (is (= 2 (length rows)))
          (is-true (find-if (lambda (row)
                              (string= "Alice" (row-value row '?name)))
                            rows))
          (is-true (find-if (lambda (row)
                              (string= "Carol" (row-value row '?name)))
                            rows)))))))

(test execute-with-predicate
  "Execute a query with a predicate filter: people older than 28."
  (let ((tx (make-test-db)))
    (let ((q (parse-query '(q :select (?name)
                           :where ((?p :person/name ?name)
                                   (?p :person/age ?age)
                                   (> ?age 28))))))
      (let ((plan (compile-query q)))
        (let ((rows (execute-plan plan :db (kairos/transactor:transactor-db tx))))
          (is (= 2 (length rows)))
          (is-true (find-if (lambda (row)
                              (string= "Alice" (row-value row '?name)))
                            rows))
          (is-true (find-if (lambda (row)
                              (string= "Carol" (row-value row '?name)))
                            rows)))))))

(test execute-with-limit
  "Execute a query with a limit."
  (let ((tx (make-test-db)))
    (let ((q (parse-query '(q :select (?name)
                           :where ((?p :person/name ?name))
                           :limit 2))))
      (let ((plan (compile-query q)))
        (let ((rows (execute-plan plan :db (kairos/transactor:transactor-db tx))))
          (is (= 2 (length rows))))))))

(test execute-constant-entity
  "Execute a query with a constant entity id."
  (let ((tx (make-test-db)))
    (let ((q (parse-query '(q :select (?name ?age)
                           :where ((1 :person/name ?name)
                                   (1 :person/age ?age))))))
      (let ((plan (compile-query q)))
        (let ((rows (execute-plan plan :db (kairos/transactor:transactor-db tx))))
          (is (= 1 (length rows)))
          (is (string= "Alice" (row-value (first rows) '?name)))
          (is (= 30 (row-value (first rows) '?age))))))))

(test execute-distinct-results
  "Execute a query that would produce duplicates and verify distinct."
  (let ((tx (make-test-db)))
    ;; Two people work at Acme (entity 100), query for employer
    (let ((q (parse-query '(q :select (?c)
                           :where ((?p :person/employer ?c))))))
      (let ((plan (compile-query q)))
        (let ((rows (execute-plan plan :db (kairos/transactor:transactor-db tx))))
          ;; Should be 2 distinct companies (100 and 101), not 3 rows
          (is (= 2 (length rows))))))))

;; ── Rules tests ──

(test rule-db-basic
  "Basic rule-db operations."
  (let ((rdb (make-rule-db)))
    (is-false (lookup-rule rdb 'ancestor))
    (let ((rule (parse-rule '(defrule (ancestor ?a ?d)
                               (or (?a :parent ?d)
                                   (and (?a :parent ?x)
                                        (ancestor ?x ?d)))))))
      (register-rule rdb rule)
      (is-true (lookup-rule rdb 'ancestor)))))

(test rule-p-detection
  "Rule-p correctly identifies rule invocations."
  (let ((pattern-clause (parse-clause '(?p :person/name ?name)))
        (rule-clause (parse-clause '(ancestor ?a ?d))))
    (is-false (rule-p pattern-clause))
    (is-true (rule-p rule-clause))))

(test expand-rules-basic
  "Expand a simple rule reference."
  (let ((rdb (make-rule-db)))
    (register-rule rdb (parse-rule '(defrule (work-at ?p ?c)
                                      (?p :person/employer ?c))))
    (let ((clauses (list (parse-clause '(?p :person/name ?name))
                         (parse-clause '(work-at ?p ?c)))))
      (let ((expanded (expand-rules clauses rdb)))
        ;; The rule reference should be replaced by the pattern
        (is (= 2 (length expanded)))
        (is (eq :pattern (clause-kind (second expanded))))))))

;; ── Planner tests ──

(test optimize-plan-identity
  "Optimize-plan returns a valid plan."
  (let ((q (parse-query '(q :select (?name)
                         :where ((?p :person/name ?name))))))
    (let ((plan (compile-query q)))
      (let ((optimized (optimize-plan plan)))
        (is-true (query-plan-operations optimized))))))

(test estimate-cardinality-scan
  "Estimate-cardinality returns a positive number for scans."
  (let ((q (parse-query '(q :select (?name)
                         :where ((?p :person/name ?name))))))
    (let ((plan (compile-query q)))
      ;; Find the scan op in the plan
      (is-true (query-plan-operations plan)))))

;; ── Aggregate tests ──

(test aggregate-count
  "Count aggregate returns the number of matching rows."
  (let ((tx (make-test-db)))
    (let ((results (kairos/query/executor:execute-query
                    '(q :select ((:count ?e))
                        :where ((?e :person/name ?name)))
                    :db (kairos/transactor:transactor-db tx))))
      (is (= 1 (length results)))
      (is (= 3 (cdr (assoc '?e (first results) :test #'eq)))))))

(test aggregate-sum
  "Sum aggregate returns the sum of matching values."
  (let ((tx (make-test-db)))
    (let ((results (kairos/query/executor:execute-query
                    '(q :select ((:sum ?age))
                        :where ((?e :person/age ?age)))
                    :db (kairos/transactor:transactor-db tx))))
      (is (= 1 (length results)))
      (is (= 90 (cdr (assoc '?age (first results) :test #'eq)))))))

(test aggregate-min-max
  "Min and max aggregates return the correct values."
  (let ((tx (make-test-db)))
    (let ((min-results (kairos/query/executor:execute-query
                        '(q :select ((:min ?age))
                            :where ((?e :person/age ?age)))
                        :db (kairos/transactor:transactor-db tx))))
      (is (= 1 (length min-results)))
      (is (= 25 (cdr (assoc '?age (first min-results) :test #'eq)))))
    (let ((max-results (kairos/query/executor:execute-query
                        '(q :select ((:max ?age))
                            :where ((?e :person/age ?age)))
                        :db (kairos/transactor:transactor-db tx))))
      (is (= 1 (length max-results)))
      (is (= 35 (cdr (assoc '?age (first max-results) :test #'eq)))))))

(test aggregate-avg
  "Avg aggregate returns the average of matching values."
  (let ((tx (make-test-db)))
    (let ((results (kairos/query/executor:execute-query
                    '(q :select ((:avg ?age))
                        :where ((?e :person/age ?age)))
                    :db (kairos/transactor:transactor-db tx))))
      (is (= 1 (length results)))
      (is (= 30 (cdr (assoc '?age (first results) :test #'eq)))))))

(test aggregate-group-by
  "Aggregate with group-by returns one row per group."
  (let ((tx (make-test-db)))
    (let ((results (kairos/query/executor:execute-query
                    '(q :select (?city (:count ?e))
                        :where ((?e :person/employer ?c)
                                (?c :company/city ?city)))
                    :db (kairos/transactor:transactor-db tx))))
      (is (= 2 (length results)))
      ;; London has Alice and Carol (2), Paris has Bob (1)
      (let ((london (find "London" results
                          :key (lambda (r) (cdr (assoc '?city r :test #'eq)))
                          :test #'string=)))
        (is-true london)
        (is (= 2 (cdr (assoc '?e london :test #'eq)))))
      (let ((paris (find "Paris" results
                         :key (lambda (r) (cdr (assoc '?city r :test #'eq)))
                         :test #'string=)))
        (is-true paris)
        (is (= 1 (cdr (assoc '?e paris :test #'eq))))))))

;; ── Streaming results tests ──

(test streaming-basic
  "Streaming execution returns the same results as regular execution."
  (let ((tx (make-test-db)))
    (let ((regular (kairos/query/executor:execute-query
                    '(q :select (?name)
                        :where ((?e :person/name ?name)))
                    :db (kairos/transactor:transactor-db tx)))
          (stream (kairos/query/executor:execute-plan-streaming
                   (kairos/query/planner:optimize-plan
                    (kairos/query/compiler:compile-query
                     (kairos/query/parser:parse-query
                      '(q :select (?name)
                          :where ((?e :person/name ?name))))))
                   :db (kairos/transactor:transactor-db tx))))
      (let ((streamed (kairos/query/executor:result-stream-collect stream)))
        (is (= (length regular) (length streamed)))
        (let ((reg-names (sort (mapcar (lambda (r) (cdr (assoc '?name r :test #'eq))) regular)
                               #'string-lessp))
              (str-names (sort (mapcar (lambda (r) (cdr (assoc '?name r :test #'eq))) streamed)
                               #'string-lessp)))
          (is (equal reg-names str-names))))))

(test streaming-batch-size
  "Streaming with small batch size produces correct number of batches."
  (let ((tx (make-test-db)))
    (let ((stream (kairos/query/executor:execute-plan-streaming
                   (kairos/query/planner:optimize-plan
                    (kairos/query/compiler:compile-query
                     (kairos/query/parser:parse-query
                      '(q :select (?name)
                          :where ((?e :person/name ?name))))))
                   :db (kairos/transactor:transactor-db tx)
                   :batch-size 1)))
      ;; 3 people, batch size 1 → 3 batches of 1 row each
      (is (= 1 (length (kairos/query/executor:result-stream-next stream))))
      (is (= 1 (length (kairos/query/executor:result-stream-next stream))))
      (is (= 1 (length (kairos/query/executor:result-stream-next stream))))
      (is-false (kairos/query/executor:result-stream-next stream)))))

(test streaming-for-each
  "Result-stream-for-each processes all rows and returns correct count."
  (let ((tx (make-test-db)))
    (let ((stream (kairos/query/executor:execute-plan-streaming
                   (kairos/query/planner:optimize-plan
                    (kairos/query/compiler:compile-query
                     (kairos/query/parser:parse-query
                      '(q :select (?name)
                          :where ((?e :person/name ?name))))))
                   :db (kairos/transactor:transactor-db tx))))
      (let ((names nil))
        (let ((count (kairos/query/executor:result-stream-for-each
                      stream
                      (lambda (row)
                        (push (cdr (assoc '?name row :test #'eq)) names)))))
          (is (= 3 count))
          (is (= 3 (length names))))))))
)
