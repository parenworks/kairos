;;;; tests/paging.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Tests for Phase 11 P7: paged segments (demand-loaded index
;;;; trees), history excision, and the delegating block store
;;;; (S3-ready backend protocol).

(in-package #:kairos/tests/paging)

(def-suite :kairos/paging
  :description "Paged segments, excision, and backend protocol tests."
  :in :kairos)

(in-suite :kairos/paging)

(defun make-p7-schema ()
  (kairos/schema:make-schema
   (make-instance 'kairos/schema:attribute
     :name :person/name :type kairos/schema:+type-string+
     :cardinality kairos/schema:+card-one+)
   (make-instance 'kairos/schema:attribute
     :name :person/age :type kairos/schema:+type-integer+
     :cardinality kairos/schema:+card-one+)))

(defun make-p7-db (&key (people 50))
  "A transactor with PEOPLE entities across several transactions."
  (let ((tx (kairos/transactor:make-transactor :schema (make-p7-schema))))
    (loop for i from 1 to people
          do (kairos/transactor:transact
              tx (list (kairos/datom:make-datom i :person/name
                                               (format nil "person-~A" i))
                       (kairos/datom:make-datom i :person/age (+ 20 i)))))
    tx))

(defun all-people (view)
  "Every person's name through a query, sorted."
  (sort (mapcar (lambda (r) (cdr (assoc '?name r :test #'eq)))
                (kairos/query/executor:execute-query
                 '(q :select (?name)
                     :where ((?p :person/name ?name)))
                 :db view :rules nil :schema (make-p7-schema)))
        #'string<))

(test evict-preserves-query-results
  "A basis evicted to the block store answers queries identically
to the hot original: every entity, attribute, and value survives
the serialize/deserialize round trip."
  (let* ((tx (make-p7-db))
         (hot (kairos/transactor:transactor-db tx))
         (store (kairos/storage/block:make-memory-block-store))
         (cold (kairos/paging:basis-evict
                (kairos/transactor:basis-view-source hot) store)))
    ;; The cold basis carries lazy proxies, not trees.
    (is (null (kairos/paging:basis-loaded-p cold)))
    ;; And answers identically.
    (is (equal (all-people hot)
               (all-people (kairos/transactor:make-basis-view cold))))
    ;; After a query, the trees it touched are materialized (a
    ;; single-name query loads the indexes it reads, not all four).
    (is-true (some #'kairos/paging::lazy-btree-loaded-p
                  (list (kairos/paging::index-tree
                         (kairos/transactor:basis-index cold :eavt) :eavt)
                        (kairos/paging::index-tree
                         (kairos/transactor:basis-index cold :aevt) :aevt)
                        (kairos/paging::index-tree
                         (kairos/transactor:basis-index cold :avet) :avet)
                        (kairos/paging::index-tree
                         (kairos/transactor:basis-index cold :vaet) :vaet))))))

(test evicted-basis-supports-entity-lookup
  "Point lookups through an evicted basis reload the tree on demand:
entity lookup, attribute search, and value lookup all work."
  (let* ((tx (make-p7-db :people 10))
         (basis (kairos/transactor:transactor-full-db tx))
         (store (kairos/storage/block:make-memory-block-store))
         (cold (kairos/paging:basis-evict basis store)))
    (let ((view (kairos/transactor:make-basis-view cold)))
      (is (= 1 (length (kairos/transactor:view-search-eavt
                        view 3 :person/name))))
      (is (string= "person-3"
                   (kairos/datom:datom-v
                    (first (kairos/transactor:view-search-eavt
                            view 3 :person/name)))))
      (is (= 1 (length (kairos/transactor:view-lookup-value
                        view :person/name "person-7"))))
      (is (= 10 (length (kairos/transactor:view-lookup-attribute
                         view :person/name)))))))

(test evicted-basis-transacts-again
  "A transactor can keep writing after its basis was evicted: the
write path materializes the lazy trees it touches."
  (let* ((tx (make-p7-db :people 5))
         (store (kairos/storage/block:make-memory-block-store)))
    ;; Evict the full basis directly.
    (setf (slot-value tx 'kairos/transactor::full-db)
          (kairos/paging:basis-evict
           (kairos/transactor:transactor-full-db tx) store))
    ;; Write on top of the cold basis.
    (let ((view (kairos/transactor:transact
                 tx (list (kairos/datom:make-datom 99 :person/name "late")))))
      (is (= 1 (length (kairos/transactor:view-search-eavt
                        view 99 :person/name))))
      ;; The old data survived the round trip too.
      (is (= 1 (length (kairos/transactor:view-search-eavt
                        view 3 :person/name)))))))

(defclass counting-store (kairos/storage/block:memory-block-store)
  ((reads :accessor store-reads :initform 0)))

(defmethod kairos/storage/block:block-store-get :before ((store counting-store) id)
  (declare (ignore id))
  (incf (store-reads store)))

(test entity-ranges-route-and-merge
  (let* ((tx (make-p7-db :people 20))
         (stores (loop repeat 3 collect (make-instance 'counting-store)))
         (base (transactor-full-db tx))
         (split (basis-shard base '(10 21) stores))
         (view (make-basis-view split)))
    (is (equal "person-10" (getf (view-pull view 10) :person/name)))
    (is (equal '(0 1 0) (mapcar #'store-reads stores)))
    (is (equal (all-people (transactor-db tx)) (all-people view)))
    (is (equal '(9 10 11) (mapcar #'kairos/datom:datom-e
                                 (view-range-avet view :person/age 29 31))))
    (let* ((next (apply-transaction split (list (make-datom 3 :person/name "Changed")
                                               (make-datom 21 :person/name "New")) 21))
           (flat (basis-evict next (kairos/storage/block:make-memory-block-store))))
      (is (equal "person-3" (getf (view-pull (db-as-of next 20) 3) :person/name)))
      (is (equal "Changed" (getf (view-pull (make-basis-view next) 3) :person/name)))
      (is (equal "New" (getf (view-pull (make-basis-view flat) 21) :person/name)))
      (is (null (view-lookup-entity view 21))))
    (signals error (basis-shard base '(21 10) stores))))

(test paging-loads-only-the-search-path
  (let* ((tx (make-p7-db :people 150))
         (hot (transactor-full-db tx))
         (store (make-instance 'counting-store))
         (cold (basis-evict hot store :cache-capacity 2))
         (view (make-basis-view cold))
         (count (length (kairos/storage/block:block-store-list store))))
    (is (> count 4))
    (is (= 0 (store-reads store)))
    (is (= 2 (length (view-lookup-entity view 5))))
    (is (= 2 (store-reads store)))
    (view-lookup-entity view 5)
    (is (= 2 (store-reads store)))
    (view-lookup-entity view 75)
    (view-lookup-entity view 145)
    (let ((before (store-reads store)))
      (view-lookup-entity view 5)
      (is (> (store-reads store) before)))
    (is (equal (all-people (transactor-db tx)) (all-people view)))
    (let* ((again (basis-evict cold store))
           (tree (kairos/paging::index-tree (basis-index again :eavt) :eavt)))
      (is (not (kairos/paging::lazy-btree-loaded-p tree)))
      (is (= count (length (kairos/storage/block:block-store-list store))))
      (is (= 2 (length (view-lookup-entity (make-basis-view again) 5)))))
    (let* ((next (apply-transaction cold (list (make-datom 5 :person/name "new")) 151))
           (again (basis-evict next store)))
      (is (equal "new" (getf (view-pull (make-basis-view again) 5) :person/name)))
      (is (equal "person-5" (getf (view-pull view 5) :person/name))))))

(test corrupt-page-does-not-poison-a-snapshot
  (let* ((store (make-instance 'counting-store))
         (cold (basis-evict (transactor-full-db (make-p7-db :people 3)) store))
         (view (make-basis-view cold))
         (tree (kairos/paging::index-tree (basis-index cold :eavt) :eavt))
         (id (lazy-btree-block-id tree))
         (bytes (kairos/storage/block:block-store-get store id)))
    (kairos/storage/block:block-store-delete store id)
    (signals error (view-lookup-entity view 1))
    (kairos/storage/block:block-store-put-with-id store id (subseq bytes 1))
    (signals kairos/storage/block:block-corruption (view-lookup-entity view 1))
    (kairos/storage/block:block-store-put store bytes)
    (is (= 2 (length (view-lookup-entity view 1))))))

(test double-evict-is-idempotent
  "Evicting an already-cold basis is a no-op (the proxies pass
through)."
  (let* ((tx (make-p7-db :people 3))
         (basis (kairos/transactor:transactor-full-db tx))
         (store (kairos/storage/block:make-memory-block-store))
         (cold (kairos/paging:basis-evict basis store))
         (colder (kairos/paging:basis-evict cold store)))
    (is (null (kairos/paging:basis-loaded-p colder)))
    (is (equal (all-people (kairos/transactor:make-basis-view basis))
               (all-people (kairos/transactor:make-basis-view colder))))))

;; ── History excision ──

(test excise-drops-old-history-keeps-current-state
  "EXCISE-HISTORY-BEFORE removes the history below the threshold
while the current state survives unchanged: entity lookups answer
the same, but as-of views below the threshold are empty."
  (let* ((tx (kairos/transactor:make-transactor :schema (make-p7-schema))))
    ;; tx 1..3: three states of entity 1's name.
    (kairos/transactor:transact
     tx (list (kairos/datom:make-datom 1 :person/name "original")))
    (kairos/transactor:transact
     tx (list (kairos/datom:make-datom 1 :person/name "renamed")))
    (kairos/transactor:transact
     tx (list (kairos/datom:make-datom 2 :person/age 42)))
    (let* ((basis (kairos/transactor:transactor-full-db tx))
           (excised (kairos/excision:excise-history-before basis 3)))
      ;; Current state survives.
      (let ((view (kairos/transactor:make-basis-view excised)))
        (is (string= "renamed"
                     (kairos/datom:datom-v
                      (first (kairos/transactor:view-search-eavt
                              view 1 :person/name)))))
        (is (= 42 (kairos/datom:datom-v
                    (first (kairos/transactor:view-search-eavt
                            view 2 :person/age))))))
      ;; History below the threshold is gone: as-of tx 1 is empty.
      (let ((as-of (kairos/transactor:db-as-of excised 1)))
        (is (null (kairos/transactor:view-scan-datoms as-of)))))))

(test excise-rebuilds-stats-and-fulltext
  "The excised basis carries fresh statistics and full-text folds:
the planner and search work against it consistently."
  (let* ((tx (kairos/transactor:make-transactor :schema (make-p7-schema))))
    (kairos/transactor:transact
     tx (list (kairos/datom:make-datom 1 :person/name "alpha words")))
    (kairos/transactor:transact
     tx (list (kairos/datom:make-datom 1 :person/name "beta words")))
    (let* ((basis (kairos/transactor:transactor-full-db tx))
           (excised (kairos/excision:excise-history-before basis 2)))
      ;; Stats: one active name (beta words), not two.
      (is (= 1 (getf (gethash :person/name
                               (kairos/transactor:basis-stats excised))
                     :count)))
      ;; Fulltext: only the current words are indexed.
      (is (null (kairos/transactor:fulltext-search
                 (kairos/transactor:make-basis-view excised) "alpha")))
      (is (equal '(1) (kairos/transactor:fulltext-search
                       (kairos/transactor:make-basis-view excised) "beta"))))))
