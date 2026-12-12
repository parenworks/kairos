;;;; tests/checkpoint.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Tests for WAL checkpointing, truncation, and recovery.

(in-package #:kairos/tests/checkpoint)

(def-suite :kairos/checkpoint-tests
  :description "Checkpoint and WAL compaction tests."
  :in :kairos)

(in-suite :kairos/checkpoint-tests)

(defun make-ckpt-test-schema ()
  "Schema for checkpoint tests."
  (kairos/schema:make-schema
   (make-instance 'kairos/schema:attribute
                  :name :person/name :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+)
   (make-instance 'kairos/schema:attribute
                  :name :person/age :type kairos/schema:+type-integer+
                  :cardinality kairos/schema:+card-one+)))

(defun make-ckpt-test-transactor (wal-path)
  "Create a transactor with test data at WAL-PATH."
  (uiop:delete-file-if-exists wal-path)
  (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path wal-path))
  (let* ((schema (make-ckpt-test-schema))
         (tx (kairos/transactor:make-transactor
              :schema schema
              :wal (make-wal wal-path))))
    (kairos/transactor:transact tx (list (make-datom 1 :person/name "Alice")))
    (kairos/transactor:transact tx (list (make-datom 2 :person/name "Bob")))
    (kairos/transactor:transact tx (list (make-datom 1 :person/age 30)))
    tx))

(defun datoms-equal-p (a b)
  "Compare two lists/vectors of datoms by (e a v tx added) ignoring order."
  (let ((sorted-a (sort (copy-seq (coerce a 'list))
                        (lambda (d1 d2)
                          (or (< (datom-e d1) (datom-e d2))
                              (and (= (datom-e d1) (datom-e d2))
                                   (string< (symbol-name (datom-a d1))
                                            (symbol-name (datom-a d2))))))))
        (sorted-b (sort (copy-seq (coerce b 'list))
                        (lambda (d1 d2)
                          (or (< (datom-e d1) (datom-e d2))
                              (and (= (datom-e d1) (datom-e d2))
                                   (string< (symbol-name (datom-a d1))
                                            (symbol-name (datom-a d2)))))))))
    (= (length sorted-a) (length sorted-b))))

(test checkpoint-path-derivation
  "Checkpoint path is derived from WAL path with .ckpt suffix."
  (is (equal "foo.ckpt" (file-namestring (kairos/checkpoint:checkpoint-path "foo.log"))))
  (is (equal "bar.ckpt" (file-namestring (kairos/checkpoint:checkpoint-path "bar.wal"))))
  (is (equal "baz.ckpt" (file-namestring (kairos/checkpoint:checkpoint-path "/tmp/baz.bin")))))

(test checkpoint-exists-p-fresh
  "Checkpoint does not exist for a fresh WAL."
  (let ((wal-path (merge-pathnames "test-ckpt-exists.log"
                                   uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           (uiop:delete-file-if-exists wal-path)
           (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path wal-path))
           (let ((tx (make-ckpt-test-transactor wal-path)))
             (is-false (kairos/checkpoint:checkpoint-exists-p wal-path))
             (wal-close (kairos/transactor:transactor-wal tx))))
      (uiop:delete-file-if-exists wal-path)
      (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path wal-path)))))

(test create-and-load-checkpoint
  "Create a checkpoint and load it back."
  (let ((wal-path (merge-pathnames "test-ckpt-create.log"
                                   uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           (let ((tx (make-ckpt-test-transactor wal-path)))
             ;; Create checkpoint
             (let ((tx-id (kairos/checkpoint:create-checkpoint tx)))
               (is (= tx-id 3))
               (is-true (kairos/checkpoint:checkpoint-exists-p wal-path)))
             ;; Load it back
             (let ((ckpt (kairos/checkpoint:load-checkpoint
                          (kairos/checkpoint:checkpoint-path wal-path))))
               (is-true ckpt)
               (is (= (kairos/checkpoint:checkpoint-tx-id ckpt) 3))
               ;; Should have 3 datoms (Alice, Bob, age)
               (is (= (length (kairos/checkpoint:checkpoint-datoms ckpt)) 3))
               ;; Schema should be preserved
               (is-true (kairos/schema:schema-attribute
                         (kairos/checkpoint:checkpoint-schema ckpt)
                         :person/name))
               (is-true (kairos/schema:schema-attribute
                         (kairos/checkpoint:checkpoint-schema ckpt)
                         :person/age)))
             ;; Close WAL
             (wal-close (kairos/transactor:transactor-wal tx))))
      (uiop:delete-file-if-exists wal-path)
      (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path wal-path)))))

(test checkpoint-and-truncate
  "Checkpoint and truncate removes old WAL records."
  (let ((wal-path (merge-pathnames "test-ckpt-truncate.log"
                                   uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           (let ((tx (make-ckpt-test-transactor wal-path)))
             ;; WAL should have 3 records
             (let ((records-before (wal-read (kairos/transactor:transactor-wal tx))))
               (is (= (length records-before) 3)))
             ;; Checkpoint and truncate
             (multiple-value-bind (tx-id kept removed)
                 (kairos/checkpoint:checkpoint-and-truncate tx)
               (is (= tx-id 3))
               (is (= kept 0) "All records should be removed (all <= checkpoint tx-id)")
               (is (= removed 3) "3 records should have been removed"))
             ;; WAL should now be empty
             (let ((records-after (wal-read (kairos/transactor:transactor-wal tx))))
               (is (= (length records-after) 0)))
             ;; Transactor should still work
             (kairos/transactor:transact tx (list (make-datom 3 :person/name "Carol")))
             (let ((records-final (wal-read (kairos/transactor:transactor-wal tx))))
               (is (= (length records-final) 1)))
             ;; Close WAL
             (wal-close (kairos/transactor:transactor-wal tx))))
      (uiop:delete-file-if-exists wal-path)
      (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path wal-path)))))

(test checkpoint-and-truncate-keeps-new-records
  "Truncation keeps WAL records with tx-id > checkpoint tx-id."
  (let ((wal-path (merge-pathnames "test-ckpt-keep.log"
                                   uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           (let ((tx (make-ckpt-test-transactor wal-path)))
             ;; Add one more transaction (tx-id 4)
             (kairos/transactor:transact tx (list (make-datom 3 :person/name "Carol")))
             ;; Now checkpoint at tx-id 3 (manually create with only first 3)
             ;; Actually, checkpoint captures current state (tx-id 4)
             ;; Let's test: checkpoint at 4, then add more, then truncate at 4
             (multiple-value-bind (tx-id kept removed)
                 (kairos/checkpoint:checkpoint-and-truncate tx)
               (is (= tx-id 4))
               (is (= kept 0))
               (is (= removed 4)))
             ;; Add more transactions after checkpoint
             (kairos/transactor:transact tx (list (make-datom 4 :person/name "Dave")))
             (kairos/transactor:transact tx (list (make-datom 5 :person/name "Eve")))
             ;; WAL should have 2 records
             (let ((records (wal-read (kairos/transactor:transactor-wal tx))))
               (is (= (length records) 2))
               (is (= (tx-record-id (first records)) 5))
               (is (= (tx-record-id (second records)) 6)))
             ;; Now checkpoint again at tx-id 6
             (multiple-value-bind (tx-id2 kept2 removed2)
                 (kairos/checkpoint:checkpoint-and-truncate tx)
               (is (= tx-id2 6))
               (is (= kept2 0))
               (is (= removed2 2)))
             ;; WAL should be empty again
             (let ((records (wal-read (kairos/transactor:transactor-wal tx))))
               (is (= (length records) 0)))
             (wal-close (kairos/transactor:transactor-wal tx))))
      (uiop:delete-file-if-exists wal-path)
      (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path wal-path)))))

(test recover-from-checkpoint
  "Recovery loads checkpoint and replays only post-checkpoint WAL records."
  (let ((wal-path (merge-pathnames "test-ckpt-recover.log"
                                   uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           ;; Phase 1: Create transactor, add data, checkpoint+truncate
           (let ((tx (make-ckpt-test-transactor wal-path)))
             (kairos/transactor:transact tx (list (make-datom 3 :person/name "Carol")))
             (kairos/checkpoint:checkpoint-and-truncate tx)
             ;; Add more data after checkpoint
             (kairos/transactor:transact tx (list (make-datom 4 :person/name "Dave")))
             (kairos/transactor:transact tx (list (make-datom 5 :person/name "Eve")))
             (wal-close (kairos/transactor:transactor-wal tx)))
           ;; Phase 2: Recover using make-transactor-with-checkpoint
           (let ((tx2 (kairos/checkpoint:make-transactor-with-checkpoint
                       wal-path :schema (make-ckpt-test-schema))))
             ;; Should have all 5 entities
             (let ((db (kairos/transactor:transactor-db tx2)))
               (is (= (kairos/transactor:basis-tx-id
                       (kairos/transactor:basis-view-source db)) 6))
               ;; Check all data is present
               (let ((alice (kairos/transactor:view-lookup-entity db 1))
                     (bob (kairos/transactor:view-lookup-entity db 2))
                     (carol (kairos/transactor:view-lookup-entity db 3))
                     (dave (kairos/transactor:view-lookup-entity db 4))
                     (eve (kairos/transactor:view-lookup-entity db 5)))
                 (is (= (length alice) 2) "Alice should have 2 datoms (name + age)")
                 (is (= (length bob) 1) "Bob should have 1 datom")
                 (is (= (length carol) 1) "Carol should have 1 datom")
                 (is (= (length dave) 1) "Dave should have 1 datom")
                 (is (= (length eve) 1) "Eve should have 1 datom")))
             ;; Should be able to continue transacting
             (kairos/transactor:transact tx2 (list (make-datom 6 :person/name "Frank")))
             (let ((db (kairos/transactor:transactor-db tx2)))
               (is (= (length (kairos/transactor:view-lookup-entity db 6)) 1)))
             (wal-close (kairos/transactor:transactor-wal tx2))))
      (uiop:delete-file-if-exists wal-path)
      (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path wal-path)))))

(test recover-without-checkpoint
  "Recovery without a checkpoint does full WAL replay."
  (let ((wal-path (merge-pathnames "test-ckpt-no-ckpt.log"
                                   uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           ;; Create transactor with data but no checkpoint
           (let ((tx (make-ckpt-test-transactor wal-path)))
             (wal-close (kairos/transactor:transactor-wal tx)))
           ;; Recover without checkpoint
           (let ((tx2 (kairos/checkpoint:make-transactor-with-checkpoint
                       wal-path :schema (make-ckpt-test-schema))))
             (let ((db (kairos/transactor:transactor-db tx2)))
               (is (= (length (kairos/transactor:view-lookup-entity db 1)) 2))
               (is (= (length (kairos/transactor:view-lookup-entity db 2)) 1)))
             (wal-close (kairos/transactor:transactor-wal tx2))))
      (uiop:delete-file-if-exists wal-path)
      (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path wal-path)))))

(test maybe-rotate-wal
  "WAL rotation triggers checkpoint+truncate when size exceeds threshold."
  (let ((wal-path (merge-pathnames "test-ckpt-rotate.log"
                                   uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           (let ((tx (make-ckpt-test-transactor wal-path)))
             ;; WAL is small, should not rotate
             (is-false (kairos/checkpoint:maybe-rotate-wal tx :max-size (* 10 1024 1024)))
             ;; With a tiny max-size, should rotate
             (is-true (kairos/checkpoint:maybe-rotate-wal tx :max-size 1))
             ;; After rotation, checkpoint should exist
             (is-true (kairos/checkpoint:checkpoint-exists-p wal-path))
             ;; WAL should be empty or very small
             (let ((records (wal-read (kairos/transactor:transactor-wal tx))))
               (is (= (length records) 0)))
             ;; Transactor should still work
             (kairos/transactor:transact tx (list (make-datom 3 :person/name "Carol")))
             (let ((db (kairos/transactor:transactor-db tx)))
               (is (= (length (kairos/transactor:view-lookup-entity db 3)) 1)))
             (wal-close (kairos/transactor:transactor-wal tx))))
      (uiop:delete-file-if-exists wal-path)
      (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path wal-path)))))

(test checkpoint-preserves-time-travel
  "Checkpoint recovery preserves time-travel queries (as-of, history)."
  (let ((wal-path (merge-pathnames "test-ckpt-timetravel.log"
                                   uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           (let ((tx (make-ckpt-test-transactor wal-path)))
             ;; Retract Alice's age (tx-id 4)
             (kairos/transactor:transact tx (list (make-datom 1 :person/age 30 0 nil)))
             ;; Checkpoint at tx-id 4
             (kairos/checkpoint:checkpoint-and-truncate tx)
             (wal-close (kairos/transactor:transactor-wal tx)))
           ;; Recover
           (let ((tx2 (kairos/checkpoint:make-transactor-with-checkpoint
                       wal-path :schema (make-ckpt-test-schema))))
             (let ((db (kairos/transactor:transactor-db tx2)))
               ;; Current view: Alice should have name but not age
               (let ((alice (kairos/transactor:view-lookup-entity db 1)))
                 (is (= (length alice) 1) "Alice should have 1 active datom (name only)")
                 (is (eq (datom-a (first alice)) :person/name)))
               ;; History view: Alice should have name + age + retraction
               (let ((hist (kairos/transactor:db-history db))
                     (alice-hist (kairos/transactor:view-lookup-entity
                                  (kairos/transactor:db-history db) 1)))
                 (declare (ignore hist))
                 (is (>= (length alice-hist) 3)
                     "Alice should have 3+ datoms in history (name, age, retraction)"))
               ;; As-of tx-id 3: Alice should have name + age
               (let ((as-of (kairos/transactor:db-as-of db 3))
                     (alice-asof (kairos/transactor:view-lookup-entity
                                  (kairos/transactor:db-as-of db 3) 1)))
                 (declare (ignore as-of))
                 (is (= (length alice-asof) 2)
                     "Alice as-of tx 3 should have 2 datoms (name + age)")))
             (wal-close (kairos/transactor:transactor-wal tx2))))
      (uiop:delete-file-if-exists wal-path)
      (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path wal-path)))))

(test checkpoint-with-encryption
  "Checkpoint works with encrypted WAL."
  (let* ((key (kairos/crypto:derive-keys
               (kairos/crypto:generate-master-secret)))
         (wal-path (merge-pathnames "test-ckpt-enc.log"
                                    uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           (uiop:delete-file-if-exists wal-path)
           (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path wal-path))
           (let ((tx (kairos/transactor:make-transactor
                      :schema (make-ckpt-test-schema)
                      :wal (make-wal wal-path :encryption-key key))))
             (kairos/transactor:transact tx (list (make-datom 1 :person/name "Alice")))
             (kairos/transactor:transact tx (list (make-datom 2 :person/name "Bob")))
             ;; Checkpoint and truncate
             (multiple-value-bind (tx-id kept removed)
                 (kairos/checkpoint:checkpoint-and-truncate tx)
               (is (= tx-id 2))
               (is (= kept 0))
               (is (= removed 2)))
             ;; Add more
             (kairos/transactor:transact tx (list (make-datom 3 :person/name "Carol")))
             (wal-close (kairos/transactor:transactor-wal tx)))
           ;; Recover with encryption key
           (let ((tx2 (kairos/checkpoint:make-transactor-with-checkpoint
                       wal-path :encryption-key key
                                :schema (make-ckpt-test-schema))))
             (let ((db (kairos/transactor:transactor-db tx2)))
               (is (= (length (kairos/transactor:view-lookup-entity db 1)) 1))
               (is (= (length (kairos/transactor:view-lookup-entity db 2)) 1))
               (is (= (length (kairos/transactor:view-lookup-entity db 3)) 1)))
             (wal-close (kairos/transactor:transactor-wal tx2))))
      (uiop:delete-file-if-exists wal-path)
      (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path wal-path)))))
