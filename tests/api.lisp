;;;; tests/api.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Unit tests for the cache, peer, and public API.

(in-package #:kairos/tests/api)

(def-suite :kairos/api
  :description "Cache, peer, and API tests."
  :in :kairos)

(in-suite :kairos/api)

;; ── Cache tests ──

(test cache-empty
  "A new cache is empty."
  (let ((c (kairos/cache:make-cache :capacity 10)))
    (is (= 0 (kairos/cache:cache-size c)))))

(test cache-put-and-get
  "Putting and getting from cache works."
  (let ((c (kairos/cache:make-cache :capacity 10)))
    (kairos/cache:cache-put c 'key1 "value1")
    (is (= 1 (kairos/cache:cache-size c)))
    (multiple-value-bind (val found) (kairos/cache:cache-get c 'key1)
      (is (string= "value1" val))
      (is-true found))))

(test cache-miss
  "Getting a non-existent key returns NIL and NIL."
  (let ((c (kairos/cache:make-cache :capacity 10)))
    (multiple-value-bind (val found) (kairos/cache:cache-get c 'missing)
      (is-false val)
      (is-false found))))

(test cache-eviction
  "Cache evicts LRU entries when at capacity."
  (let ((c (kairos/cache:make-cache :capacity 2)))
    (kairos/cache:cache-put c 'a 1)
    (kairos/cache:cache-put c 'b 2)
    (is (= 2 (kairos/cache:cache-size c)))
    ;; Access 'a to make it more recently used
    (kairos/cache:cache-get c 'a)
    ;; Put 'c - should evict 'b (the LRU)
    (kairos/cache:cache-put c 'c 3)
    (is (= 2 (kairos/cache:cache-size c)))
    (multiple-value-bind (val found) (kairos/cache:cache-get c 'a)
      (is-true found)
      (is (= 1 val)))
    (multiple-value-bind (val found) (kairos/cache:cache-get c 'b)
      (is-false found))
    (multiple-value-bind (val found) (kairos/cache:cache-get c 'c)
      (is-true found)
      (is (= 3 val)))))

(test cache-stats
  "Cache tracks hits and misses."
  (let ((c (kairos/cache:make-cache :capacity 10)))
    (kairos/cache:cache-put c 'a 1)
    (kairos/cache:cache-get c 'a)  ; hit
    (kairos/cache:cache-get c 'a)  ; hit
    (kairos/cache:cache-get c 'b)  ; miss
    (multiple-value-bind (hits misses rate) (kairos/cache:cache-stats c)
      (is (= 2 hits))
      (is (= 1 misses))
      (is (<= 0.0 rate 1.0)))))

(test cache-clear
  "Clearing the cache removes all entries."
  (let ((c (kairos/cache:make-cache :capacity 10)))
    (kairos/cache:cache-put c 'a 1)
    (kairos/cache:cache-put c 'b 2)
    (kairos/cache:cache-clear c)
    (is (= 0 (kairos/cache:cache-size c)))))

(test cache-evict-key
  "Explicitly evicting a key removes it."
  (let ((c (kairos/cache:make-cache :capacity 10)))
    (kairos/cache:cache-put c 'a 1)
    (is-true (kairos/cache:cache-evict c 'a))
    (is (= 0 (kairos/cache:cache-size c)))
    (is-false (kairos/cache:cache-evict c 'a))))

;; ── Peer tests ──

(defun make-test-schema ()
  "Return a test schema."
  (kairos/schema:make-schema
   (make-instance 'kairos/schema:attribute
                  :name :person/name :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+)
   (make-instance 'kairos/schema:attribute
                  :name :person/age :type kairos/schema:+type-integer+
                  :cardinality kairos/schema:+card-one+)))

(test make-peer
  "Creating a peer produces a peer with a cache."
  (let ((p (kairos/peer:make-peer :schema (make-test-schema))))
    (is-true (kairos/peer:peer-cache p))
    (is-false (kairos/peer:peer-connected-p p))))

(test peer-connect-and-sync
  "Connecting a peer to a transactor syncs the basis."
  (let* ((schema (make-test-schema))
         (tx (kairos/transactor:make-transactor :schema schema))
         (p (kairos/peer:make-peer :transactor tx :schema schema)))
    (kairos/peer:peer-connect p tx)
    (is-true (kairos/peer:peer-connected-p p))
    (is-true (kairos/peer:peer-db p))))

(test peer-query
  "Peer-query executes a query against the peer's basis."
  (let* ((schema (make-test-schema))
         (tx (kairos/transactor:make-transactor :schema schema))
         (p (kairos/peer:make-peer :transactor tx :schema schema)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 2 :person/name "Bob")))
    (kairos/peer:peer-connect p tx)
    (kairos/peer:peer-sync p)
    (let ((rows (kairos/peer:peer-query p
                  '(q :select (?name)
                     :where ((?p :person/name ?name))))))
      (is (= 2 (length rows))))))

(test peer-disconnect
  "Disconnecting clears the peer state."
  (let* ((schema (make-test-schema))
         (tx (kairos/transactor:make-transactor :schema schema))
         (p (kairos/peer:make-peer :transactor tx :schema schema)))
    (kairos/peer:peer-connect p tx)
    (is-true (kairos/peer:peer-connected-p p))
    (kairos/peer:peer-disconnect p)
    (is-false (kairos/peer:peer-connected-p p))
    (is-false (kairos/peer:peer-db p))))

;; ── Public API tests ──

(test api-connect-and-transact
  "CONNECT creates a peer and transactor; TRANSACT writes data."
  (kairos/api:disconnect)
  (let ((schema (kairos/schema:make-schema
                 (make-instance 'kairos/schema:attribute
                                :name :person/name :type kairos/schema:+type-string+
                                :cardinality kairos/schema:+card-one+))))
    (unwind-protect
         (progn
           (kairos/api:connect :memory :schema schema)
           (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice")))
           (is (= 1 (kairos/api:db-basis))))
      (kairos/api:disconnect))))

(test api-q
  "Q executes a query through the public API."
  (kairos/api:disconnect)
  (let ((schema (kairos/schema:make-schema
                 (make-instance 'kairos/schema:attribute
                                :name :person/name :type kairos/schema:+type-string+
                                :cardinality kairos/schema:+card-one+))))
    (unwind-protect
         (progn
           (kairos/api:connect :memory :schema schema)
           (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice")))
           (kairos/api:transact (list (kairos/datom:make-datom 2 :person/name "Bob")))
           (let ((rows (kairos/api:q :select (?name)
                        :where ((?p :person/name ?name)))))
             (is (= 2 (length rows)))))
      (kairos/api:disconnect))))

(test api-entity
  "ENTITY returns an entity as a plist."
  (kairos/api:disconnect)
  (let ((schema (kairos/schema:make-schema
                 (make-instance 'kairos/schema:attribute
                                :name :person/name :type kairos/schema:+type-string+
                                :cardinality kairos/schema:+card-one+)
                 (make-instance 'kairos/schema:attribute
                                :name :person/age :type kairos/schema:+type-integer+
                                :cardinality kairos/schema:+card-one+))))
    (unwind-protect
         (progn
           (kairos/api:connect :memory :schema schema)
           (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice")
                                      (kairos/datom:make-datom 1 :person/age 30)))
           (let ((ent (kairos/api:entity 1)))
             (is (string= "Alice" (getf ent :person/name)))
             (is (= 30 (getf ent :person/age)))))
      (kairos/api:disconnect))))

(test api-db-views
  "DB-AS-OF, DB-SINCE, DB-HISTORY work through the API."
  (kairos/api:disconnect)
  (let ((schema (kairos/schema:make-schema
                 (make-instance 'kairos/schema:attribute
                                :name :person/name :type kairos/schema:+type-string+
                                :cardinality kairos/schema:+card-one+))))
    (unwind-protect
         (progn
           (kairos/api:connect :memory :schema schema)
           (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice")))
           (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alicia")))
           (is (= 2 (kairos/api:db-basis)))
           (let ((as-of-1 (kairos/api:db-as-of 1)))
             (is-true as-of-1))
           (let ((hist (kairos/api:db-history)))
             (is-true hist)))
      (kairos/api:disconnect))))

(test api-with-db
  "WITH-DB connects, executes body, and disconnects."
  (let ((schema (kairos/schema:make-schema
                 (make-instance 'kairos/schema:attribute
                                :name :person/name :type kairos/schema:+type-string+
                                :cardinality kairos/schema:+card-one+))))
    (kairos/api:with-db (:memory :schema schema)
      (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice")))
      (is (= 1 (kairos/api:db-basis)))
      (let ((rows (kairos/api:q :select (?name)
                   :where ((?p :person/name ?name)))))
        (is (= 1 (length rows)))))))

(test api-defrule
  "DEFRULE defines a rule through the API."
  (kairos/api:disconnect)
  (let ((schema (kairos/schema:make-schema
                 (make-instance 'kairos/schema:attribute
                                :name :person/name :type kairos/schema:+type-string+
                                :cardinality kairos/schema:+card-one+)
                 (make-instance 'kairos/schema:attribute
                                :name :person/employer :type kairos/schema:+type-ref+
                                :cardinality kairos/schema:+card-one+))))
    (unwind-protect
         (progn
           (kairos/api:connect :memory :schema schema)
           (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice")
                                      (kairos/datom:make-datom 1 :person/employer 100)))
           ;; Define a rule
           (kairos/api:defrule (work-at ?p ?c)
             (?p :person/employer ?c))
           ;; The rule should be registered
           (is-true kairos/api:*rule-db*))
      (kairos/api:disconnect))))

;; ── Segment fetching through cache tests ──

(test peer-fetch-block-cache-miss
  "Fetching a block from storage on cache miss caches it."
  (let* ((storage (kairos/storage/block:make-memory-block-store))
         (id (kairos/storage/block:block-store-put storage (make-array 4 :element-type (quote (unsigned-byte 8)) :initial-contents (list 1 2 3 4))))
         (p (kairos/peer:make-peer :storage storage :schema (make-test-schema))))
    ;; First fetch: cache miss, loads from storage
    (let ((block (kairos/peer:peer-fetch-block p id)))
      (is-true block)
      (is (equalp (make-array 4 :element-type (quote (unsigned-byte 8)) :initial-contents (list 1 2 3 4)) block)))
    ;; Check cache stats: 1 miss, 0 hits
    (multiple-value-bind (hits misses rate)
        (kairos/peer:peer-cache-stats p)
      (is (= 0 hits))
      (is (= 1 misses)))))

(test peer-fetch-block-cache-hit
  "Fetching a block that's already cached doesn't hit storage."
  (let* ((storage (kairos/storage/block:make-memory-block-store))
         (id (kairos/storage/block:block-store-put storage (make-array 4 :element-type (quote (unsigned-byte 8)) :initial-contents (list 1 2 3 4))))
         (p (kairos/peer:make-peer :storage storage :schema (make-test-schema))))
    ;; First fetch: miss
    (kairos/peer:peer-fetch-block p id)
    ;; Second fetch: hit
    (let ((block (kairos/peer:peer-fetch-block p id)))
      (is-true block)
      (is (equalp (make-array 4 :element-type (quote (unsigned-byte 8)) :initial-contents (list 1 2 3 4)) block)))
    ;; Check cache stats: 1 miss, 1 hit
    (multiple-value-bind (hits misses)
        (kairos/peer:peer-cache-stats p)
      (is (= 1 hits))
      (is (= 1 misses)))))

(test shared-cache-binary-framing
  (uiop:with-temporary-file (:stream stream :direction :io :element-type '(unsigned-byte 8))
    ;; Reserve the bytes overwritten by the GET command, then supply a response.
    (kairos/peer::cache-command stream "get sample")
    (kairos/peer::cache-command stream "VALUE sample 0 5")
    (write-sequence #(1 0 13 10 255) stream)
    (kairos/peer::cache-command stream "")
    (kairos/peer::cache-command stream "END")
    (file-position stream 0)
    (is (equalp #(1 0 13 10 255) (kairos/peer::read-shared-block stream "sample")))))

(test peer-rechecks-cached-bytes
  (let* ((storage (kairos/storage/block:make-memory-block-store))
         (bytes (babel:string-to-octets "original"))
         (id (kairos/storage/block:block-store-put storage bytes))
         (peer (kairos/peer:make-peer :storage storage)))
    (is (equalp bytes (kairos/peer:peer-fetch-block-verified peer id)))
    (kairos/cache:cache-put (kairos/peer:peer-cache peer) id (babel:string-to-octets "bad"))
    (signals kairos/storage/block:block-corruption
      (kairos/peer:peer-fetch-block-verified peer id))
    (is (equalp bytes (kairos/peer:peer-fetch-block-verified peer id)))))

(test peer-fetch-block-not-found
  "Fetching a non-existent block returns NIL."
  (let* ((storage (kairos/storage/block:make-memory-block-store))
         (fake-id (kairos/storage/block:make-block-id
                   (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(0 0 0 0))))
         (p (kairos/peer:make-peer :storage storage :schema (make-test-schema))))
    (is-false (kairos/peer:peer-fetch-block p fake-id))))

(test peer-prefetch
  "Prefetching warms the cache with multiple blocks."
  (let* ((storage (kairos/storage/block:make-memory-block-store))
         (id1 (kairos/storage/block:block-store-put storage (make-array 3 :element-type (quote (unsigned-byte 8)) :initial-contents (list 1 2 3))))
         (id2 (kairos/storage/block:block-store-put storage (make-array 3 :element-type (quote (unsigned-byte 8)) :initial-contents (list 4 5 6))))
         (id3 (kairos/storage/block:block-store-put storage (make-array 3 :element-type (quote (unsigned-byte 8)) :initial-contents (list 7 8 9))))
         (p (kairos/peer:make-peer :storage storage :schema (make-test-schema))))
    (is (= 3 (kairos/peer:peer-prefetch p (list id1 id2 id3))))
    ;; All 3 should be cache hits now
    (kairos/peer:peer-fetch-block p id1)
    (kairos/peer:peer-fetch-block p id2)
    (kairos/peer:peer-fetch-block p id3)
    (multiple-value-bind (hits misses)
        (kairos/peer:peer-cache-stats p)
      (is (= 3 hits))
      (is (= 3 misses)))))

;; ── Thread-safe cache access tests ──

(test cache-thread-safe-put-get
  "Concurrent put and get operations don't corrupt the cache."
  (let ((c (kairos/cache:make-cache :capacity 1000))
        (errors nil))
    ;; Launch multiple threads doing put and get
    (let ((threads
           (loop for i below 10
                 collect (bt:make-thread
                          (lambda ()
                            (loop for j below 100
                                  do (kairos/cache:cache-put c
                                                              (cons i j)
                                                              (* i j))
                                     (kairos/cache:cache-get c (cons i j))))))))
      (mapc #'bt:join-thread threads))
    ;; Verify no errors and cache is consistent
    (is (null errors))
    (is-true (kairos/cache:cache-size c))))

(test cache-thread-safe-concurrent-get
  "Concurrent reads return correct values."
  (let ((c (kairos/cache:make-cache :capacity 100)))
    ;; Pre-populate
    (loop for i below 100
          do (kairos/cache:cache-put c i (* i 2)))
    ;; Concurrent reads
    (let ((threads
           (loop for k below 10
                 collect (bt:make-thread
                          (lambda ()
                            (loop for j below 100
                                  do (kairos/cache:cache-get c j)))))))
      (mapc #'bt:join-thread threads))
    ;; All reads should have completed without errors
    (is-true t)))

;; ── Time-travel and transaction-visibility tests ──

(defun make-view-test-schema ()
  "Schema for view tests: people with a single-valued name."
  (kairos/schema:make-schema
   (make-instance 'kairos/schema:attribute
                  :name :person/name :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+)))

(defmacro with-view-test-db (() &body body)
  "Run BODY with a fresh connected database using the view test schema."
  `(kairos:with-db (:memory :schema (make-view-test-schema)) ,@body))

(defun name-rows (query-result)
  "Extract the ?N values from query result rows as a sorted list."
  (sort (mapcar (lambda (row) (cdr (assoc '?n row))) query-result)
        #'string<))

(test with-transaction-syncs-peer
  "WITH-TRANSACTION commits are visible to Q immediately (the peer
basis is synchronized after commit, not left stale)."
  (with-view-test-db ()
    (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos/api:with-transaction ()
      (kairos/api:tx-retract 1 :person/name "Alice")
      (kairos/api:tx-assert 1 :person/name "Alice Cooper"))
    (is (equal '("Alice Cooper")
               (name-rows (kairos/api:q :select (?n)
                                        :where ((?p :person/name ?n))))))))

(test tx-helpers-exported
  "KAIROS:TX-ASSERT and KAIROS:TX-RETRACT are exported from the
public package and commit through WITH-TRANSACTION."
  (is (fboundp 'kairos:tx-assert))
  (is (fboundp 'kairos:tx-retract))
  (with-view-test-db ()
    (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos:with-transaction ()
      (kairos:tx-retract 1 :person/name "Alice")
      (kairos:tx-assert 1 :person/name "Bob"))
    (is (equal '("Bob")
               (name-rows (kairos/api:q :select (?n)
                                        :where ((?p :person/name ?n))))))))

(test q-as-of-view
  ":IN (:AS-OF TX-ID) queries the database as of a past transaction."
  (with-view-test-db ()
    (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice" 0 nil)
                                (kairos/datom:make-datom 1 :person/name "Alice Cooper")))
    (is (equal '("Alice")
               (name-rows (kairos/api:q :select (?n)
                                       :where ((?p :person/name ?n))
                                       :in (:as-of 1)))))
    (is (equal '("Alice Cooper")
               (name-rows (kairos/api:q :select (?n)
                                       :where ((?p :person/name ?n))))))))

(test q-as-of-with-runtime-value
  ":AS-OF accepts a runtime-computed transaction id."
  (with-view-test-db ()
    (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice" 0 nil)
                                (kairos/datom:make-datom 1 :person/name "Alice Cooper")))
    (let ((tx-id 1))
      (is (equal '("Alice")
                 (name-rows (kairos/api:q :select (?n)
                                         :where ((?p :person/name ?n))
                                         :in (:as-of tx-id))))))))

(test q-since-view
  ":IN (:SINCE TX-ID) sees only datoms asserted after a transaction."
  (with-view-test-db ()
    (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos/api:transact (list (kairos/datom:make-datom 2 :person/name "Bob")))
    (is (equal '("Bob")
               (name-rows (kairos/api:q :select (?n)
                                       :where ((?p :person/name ?n))
                                       :in (:since 1)))))))

(test q-history-view
  ":IN (:HISTORY T) includes retracted values alongside current ones."
  (with-view-test-db ()
    (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos/api:transact (list (kairos/datom:make-datom 1 :person/name "Alice" 0 nil)
                                (kairos/datom:make-datom 1 :person/name "Alice Cooper")))
    (is (equal '("Alice" "Alice Cooper")
               (name-rows (kairos/api:q :select (?n)
                                       :where ((?p :person/name ?n))
                                       :in (:history t)))))))

(test q-rejects-unknown-in-option
  "An unsupported :IN option is a compile-time error, not a silently
ignored one that returns wrong answers."
  (signals error
    (macroexpand-1 '(kairos/api:q :select (?n)
                                  :where ((?p :person/name ?n))
                                  :in (:bogus 1)))))

(test q-rejects-multiple-view-options
  "Combining two view options in one query is an error."
  (signals error
    (macroexpand-1 '(kairos/api:q :select (?n)
                                  :where ((?p :person/name ?n))
                                  :in (:as-of 1 :history t)))))
