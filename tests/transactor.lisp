;;;; tests/transactor.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Unit tests for the transactor.

(in-package #:kairos/tests/transactor)

(def-suite :kairos/transactor
  :description "Transactor tests."
  :in :kairos)

(in-suite :kairos/transactor)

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
                  :doc "Person's email")))

(defun make-test-transactor ()
  "Return a transactor with test schema and no WAL (in-memory)."
  (kairos/transactor:make-transactor :schema (make-test-schema)))

;; ── Basis tests ──

(test basis-empty
  "A new basis is empty."
  (is-true (kairos/transactor:basis-empty-p (kairos/transactor:make-basis))))

(test basis-tx-id-default
  "A new basis has tx-id 0."
  (is (= 0 (kairos/transactor:basis-tx-id (kairos/transactor:make-basis)))))

;; ── Transactor creation ──

(test make-transactor-no-wal
  "A transactor with no WAL starts with an empty basis."
  (let ((tx (make-test-transactor)))
    (is-true (kairos/transactor:basis-empty-p (kairos/transactor:transactor-db tx)))
    (is (= 0 (kairos/transactor:db-latest-tx (kairos/transactor:transactor-db tx))))))

;; ── Transact ──

(test transact-single-datom
  "Transacting a single datom updates the basis."
  (let ((tx (make-test-transactor)))
    (let ((basis (kairos/transactor:transact tx
                   (list (kairos/datom:make-datom 1 :person/name "Alice")))))
      (is (= 1 (kairos/transactor:basis-tx-id basis)))
      (is (= 1 (length (kairos/transactor:view-lookup-entity basis 1)))))))

(test transact-multiple-datoms
  "Transacting multiple datoms in one transaction assigns the same tx-id."
  (let ((tx (make-test-transactor)))
    (let ((basis (kairos/transactor:transact tx
                   (list (kairos/datom:make-datom 1 :person/name "Alice")
                         (kairos/datom:make-datom 1 :person/age 30)
                         (kairos/datom:make-datom 2 :person/name "Bob")))))
      (is (= 1 (kairos/transactor:basis-tx-id basis)))
      (is (= 2 (length (kairos/transactor:view-lookup-entity basis 1))))
      (is (= 1 (length (kairos/transactor:view-lookup-entity basis 2)))))))

(test transact-increments-tx-id
  "Successive transactions get incrementing tx-ids."
  (let ((tx (make-test-transactor)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (is (= 1 (kairos/transactor:db-basis tx)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 2 :person/name "Bob")))
    (is (= 2 (kairos/transactor:db-basis tx)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 3 :person/name "Carol")))
    (is (= 3 (kairos/transactor:db-basis tx)))))

(test transact-stamps-tx-id
  "Transacted datoms get stamped with the transaction id."
  (let ((tx (make-test-transactor)))
    (let ((d (kairos/datom:make-datom 1 :person/name "Alice" 0 t)))
      (kairos/transactor:transact tx (list d))
      (is (= 1 (kairos/datom:datom-tx d))))))

(test transact-retraction
  "Retracting a datom removes it from the current view."
  (let ((tx (make-test-transactor)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (let ((basis (kairos/transactor:transactor-db tx)))
      (is (= 1 (length (kairos/transactor:view-lookup-entity basis 1)))))
    ;; Retract
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice" 0 nil)))
    (let ((basis (kairos/transactor:transactor-db tx)))
      (is (null (kairos/transactor:view-lookup-entity basis 1))))))

(test transact-publishes-new-basis
  "After transact, the transactor's db is the new basis."
  (let ((tx (make-test-transactor)))
    (let ((basis (kairos/transactor:transact tx
                   (list (kairos/datom:make-datom 1 :person/name "Alice")))))
      (is (eq basis (kairos/transactor:transactor-db tx))))))

;; ── Validation ──

(test transact-validates-type
  "Transacting a datom with wrong type signals TYPE-MISMATCH."
  (let ((tx (make-test-transactor)))
    (handler-case
        (progn
          (kairos/transactor:transact tx
            (list (kairos/datom:make-datom 1 :person/age "not-a-number")))
          (fail "Expected TYPE-MISMATCH"))
      (kairos/conditions:type-mismatch ()
        (pass "TYPE-MISMATCH signalled correctly")))))

(test transact-validates-attribute
  "Transacting a datom with unknown attribute signals UNKNOWN-ATTRIBUTE."
  (let ((tx (make-test-transactor)))
    (handler-case
        (progn
          (kairos/transactor:transact tx
            (list (kairos/datom:make-datom 1 :unknown/attr "x")))
          (fail "Expected UNKNOWN-ATTRIBUTE"))
      (kairos/conditions:unknown-attribute ()
        (pass "UNKNOWN-ATTRIBUTE signalled correctly")))))

;; ── WAL replay ──

(test transactor-wal-replay
  "A transactor replays the WAL on startup."
  (let ((path (merge-pathnames "test-tx-replay.log" uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           ;; Write some transactions
           (let ((wal (kairos/storage/wal:make-wal path)))
             (kairos/storage/wal:wal-append wal
               (list (kairos/datom:make-datom 1 :person/name "Alice")))
             (kairos/storage/wal:wal-append wal
               (list (kairos/datom:make-datom 2 :person/name "Bob")))
             (kairos/storage/wal:wal-close wal))
           ;; Reopen - should replay
           (let ((wal (kairos/storage/wal:make-wal path))
                 (tx (kairos/transactor:make-transactor
                      :schema (make-test-schema))))
             (setf (slot-value tx 'kairos/transactor::wal) wal)
             (kairos/transactor:replay-wal tx)
            (let ((basis (kairos/transactor:transactor-db tx)))
              (is (= 2 (kairos/transactor:db-latest-tx basis)))
              (is (= 1 (length (kairos/transactor:view-lookup-entity basis 1))))
              (is (= 1 (length (kairos/transactor:view-lookup-entity basis 2)))))
            (kairos/storage/wal:wal-close wal)))
      (uiop:delete-file-if-exists path))))

;; ── Lease management ──

(test acquire-lease-succeeds
  "Acquiring a lease when none is held succeeds."
  (let ((tx (make-test-transactor)))
    (is-true (kairos/transactor:acquire-lease tx :timeout 30))
    (is-true (kairos/transactor:transactor-leader-p tx))))

(test release-lease
  "Releasing a lease clears leadership."
  (let ((tx (make-test-transactor)))
    (kairos/transactor:acquire-lease tx :timeout 30)
    (is-true (kairos/transactor:transactor-leader-p tx))
    (kairos/transactor:release-lease tx)
    (is-false (kairos/transactor:transactor-leader-p tx))))

(test reacquire-lease
  "Acquiring a lease when already held extends it."
  (let ((tx (make-test-transactor)))
    (kairos/transactor:acquire-lease tx :timeout 30)
    (is-true (kairos/transactor:acquire-lease tx :timeout 60))
    (is-true (kairos/transactor:transactor-leader-p tx))))

(test lease-expiry
  "A lease that has expired is no longer valid."
  (let ((tx (make-test-transactor)))
    (kairos/transactor:acquire-lease tx :timeout 0.1)
    (is-true (kairos/transactor:transactor-leader-p tx))
    (sleep 0.2)
    (is-false (kairos/transactor:transactor-leader-p tx))
    (is-true (kairos/transactor:lease-expired-p tx))))

(test lease-takeover
  "A transactor can take over an expired lease from another holder."
  (let ((tx1 (make-test-transactor))
        (tx2 (make-test-transactor)))
    ;; tx1 acquires a very short lease
    (is-true (kairos/transactor:acquire-lease tx1 :timeout 0.1))
    (sleep 0.2)
    ;; tx1's lease has expired
    (is-true (kairos/transactor:lease-expired-p tx1))
    ;; tx2 can take over (in a real deployment, tx2 is a separate process
    ;; with its own transactor; here we simulate by checking that acquire
    ;; succeeds when the old lease is expired)
    (is-true (kairos/transactor:acquire-lease tx2 :timeout 30))
    (is-true (kairos/transactor:transactor-leader-p tx2))))

(test lease-renewal
  "Renewing a lease extends its expiry."
  (let ((tx (make-test-transactor)))
    (kairos/transactor:acquire-lease tx :timeout 30)
    (let ((remaining-before (kairos/transactor:lease-remaining tx)))
      (sleep 0.1)
      (is-true (kairos/transactor:renew-lease tx))
      (let ((remaining-after (kairos/transactor:lease-remaining tx)))
        (is (>= remaining-after remaining-before))))))

(test lease-renewal-fails-when-not-holder
  "Renewing a lease fails when the transactor doesn't hold it."
  (let ((tx (make-test-transactor)))
    (is-false (kairos/transactor:renew-lease tx))))

(test lease-holder-id
  "Lease holder ID is returned correctly."
  (let ((tx (make-test-transactor)))
    (is-false (kairos/transactor:lease-holder tx))
    (kairos/transactor:acquire-lease tx :timeout 30)
    (is (eq (kairos/transactor:lease-holder tx)
            (kairos/transactor:transactor-lease-holder-id tx)))
    (kairos/transactor:release-lease tx)
    (is-false (kairos/transactor:lease-holder tx))))

;; ── WITH-TRANSACTION macro ──

(test with-transaction-commits
  "WITH-TRANSACTION commits collected datoms atomically."
  (let ((tx (make-test-transactor)))
    (let ((kairos/transactor:*transactor* tx))
      (kairos/transactor:with-transaction ()
        (kairos/transactor:tx-assert 1 :person/name "Alice")
        (kairos/transactor:tx-assert 1 :person/age 30)))
    (let ((basis (kairos/transactor:transactor-db tx)))
      (is (= 1 (kairos/transactor:db-latest-tx basis)))
      (is (= 2 (length (kairos/transactor:view-lookup-entity basis 1)))))))

(test with-transaction-empty
  "WITH-TRANSACTION with no assertions does not create a transaction."
  (let ((tx (make-test-transactor)))
    (let ((kairos/transactor:*transactor* tx))
      (kairos/transactor:with-transaction ()
        "just a side-effect-free body"))
    (is (= 0 (kairos/transactor:db-basis tx)))))

(test with-transaction-retraction
  "WITH-TRANSACTION supports retractions via TX-RETRACT."
  (let ((tx (make-test-transactor)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (let ((kairos/transactor:*transactor* tx))
      (kairos/transactor:with-transaction ()
        (kairos/transactor:tx-retract 1 :person/name "Alice")))
    (let ((basis (kairos/transactor:transactor-db tx)))
      (is (null (kairos/transactor:view-lookup-entity basis 1))))))

;; ── DB views ──

(test db-latest-tx
  "DB-LATEST-TX returns the tx-id of the basis."
  (let ((tx (make-test-transactor)))
    (is (= 0 (kairos/transactor:db-latest-tx (kairos/transactor:transactor-db tx))))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (is (= 1 (kairos/transactor:db-latest-tx (kairos/transactor:transactor-db tx))))))

(test db-basis
  "DB-BASIS returns the current basis token (tx-id)."
  (let ((tx (make-test-transactor)))
    (is (= 0 (kairos/transactor:db-basis tx)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (is (= 1 (kairos/transactor:db-basis tx)))))

;; ── Time travel: DB-AS-OF, DB-SINCE, DB-HISTORY ──

(test db-as-of-sees-past-state
  "DB-AS-OF returns the state at a past transaction."
  (let ((tx (make-test-transactor)))
    ;; tx 1: Alice has name "Alice"
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    ;; tx 2: Alice's name changes to "Alicia"
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alicia")))
    ;; Current view sees "Alicia"
    (let ((current (kairos/transactor:transactor-db tx)))
      (is (= 1 (length (kairos/transactor:view-lookup-entity current 1))))
      (is (string= "Alicia"
                   (kairos/datom:datom-v
                    (first (kairos/transactor:view-lookup-entity current 1))))))
    ;; As-of tx 1 sees "Alice"
    (let ((as-of-1 (kairos/transactor:db-as-of (kairos/transactor:transactor-db tx) 1)))
      (is (= 1 (length (kairos/transactor:view-lookup-entity as-of-1 1))))
      (is (string= "Alice"
                   (kairos/datom:datom-v
                    (first (kairos/transactor:view-lookup-entity as-of-1 1))))))))

(test db-as-of-before-any-data
  "DB-AS-OF before any data returns empty."
  (let ((tx (make-test-transactor)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (let ((as-of-0 (kairos/transactor:db-as-of (kairos/transactor:transactor-db tx) 0)))
      (is (null (kairos/transactor:view-lookup-entity as-of-0 1))))))

(test db-since-shows-changes
  "DB-SINCE returns only datoms after the given transaction."
  (let ((tx (make-test-transactor)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/age 30)))
    ;; Since tx 1: should only see the age datom (tx 2)
    (let ((since-1 (kairos/transactor:db-since (kairos/transactor:transactor-db tx) 1)))
      (let ((datoms (kairos/transactor:view-lookup-entity since-1 1)))
        (is (= 1 (length datoms)))
        (is (eq :person/age (kairos/datom:datom-a (first datoms))))))))

(test db-history-shows-all-versions
  "DB-HISTORY shows all versions including retractions."
  (let ((tx (make-test-transactor)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alicia")))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice" 0 nil)))
    (let ((hist (kairos/transactor:db-history (kairos/transactor:transactor-db tx))))
      (let ((datoms (kairos/transactor:view-lookup-entity hist 1)))
        ;; Should see: "Alice" (tx1, assertion), "Alice" (tx2, implicit retraction),
        ;; "Alicia" (tx2, assertion), "Alice" (tx3, explicit retraction) = 4 datoms
        (is (= 4 (length datoms)))
        ;; At least one should be a retraction
        (is-true (find-if-not #'kairos/datom:datom-added-p datoms))))))

(test retraction-preserves-history
  "Retracting a datom doesn't erase it from history."
  (let ((tx (make-test-transactor)))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
    (kairos/transactor:transact tx (list (kairos/datom:make-datom 1 :person/name "Alice" 0 nil)))
    ;; Current view: no datoms for entity 1
    (let ((current (kairos/transactor:transactor-db tx)))
      (is (null (kairos/transactor:view-lookup-entity current 1))))
    ;; As-of tx 1: sees "Alice"
    (let ((as-of-1 (kairos/transactor:db-as-of (kairos/transactor:transactor-db tx) 1)))
      (is (= 1 (length (kairos/transactor:view-lookup-entity as-of-1 1)))))
    ;; History: sees both assertion and retraction
    (let ((hist (kairos/transactor:db-history (kairos/transactor:transactor-db tx))))
      (let ((datoms (kairos/transactor:view-lookup-entity hist 1)))
        (is (= 2 (length datoms)))))))

;; ── Group commit ──

(test group-commit-single-thread
  "The group-commit path commits a single submitter's transaction and
publishes the new basis (the default path with a WAL)."
  (let ((path "/tmp/test-group-commit-single.log"))
    (uiop:delete-file-if-exists path)
    (unwind-protect
         (let* ((wal (kairos/storage/wal:make-wal path))
                (tx (kairos/transactor:make-transactor :wal wal
                                                       :schema (make-test-schema))))
           (let ((view (kairos/transactor:transact
                        tx (list (kairos/datom:make-datom 1 :person/name "Alice")))))
             (is (= 1 (kairos/transactor:basis-tx-id view)))
             (is (eq view (kairos/transactor:transactor-db tx)))
             (is (= 1 (length (kairos/transactor:view-lookup-entity
                               (kairos/transactor:transactor-db tx) 1)))))
           (kairos/storage/wal:wal-close wal))
      (uiop:delete-file-if-exists path))))

(defun %group-commit-worker (tx i per-thread lock box)
  "Submit PER-THREAD transactions from one thread: entity ids unique to
(I, J). Views land in (CAR BOX), errors in (CDR BOX), both under LOCK.
A helper so the group-commit test stays flat."
  (loop for j below per-thread
        do (handler-case
               (let ((view (kairos/transactor:transact
                            tx
                            (list (kairos/datom:make-datom
                                   (+ 1 (* i per-thread) j)
                                   :person/age
                                   (+ (* i per-thread) j))))))
                 (bt:with-lock-held (lock)
                   (push view (car box))))
             (error (e)
               (bt:with-lock-held (lock)
                 (push e (cdr box)))))))

(test group-commit-concurrent
  "Concurrent submitters all commit; every transaction lands in the WAL
exactly once with a unique, consecutive tx-id; the final basis sees all
of them."
  (let ((path "/tmp/test-group-commit-concurrent.log")
        (threads 8)
        (per-thread 5))
    (uiop:delete-file-if-exists path)
    (unwind-protect
         (let* ((wal (kairos/storage/wal:make-wal path))
                (tx (kairos/transactor:make-transactor
                     :wal wal :schema (make-test-schema)))
                (lock (bt:make-lock))
                (box (cons nil nil)))
           (let ((workers
                   (loop for i below threads
                         collect (let ((worker i))
                                   (bt:make-thread
                                    (lambda ()
                                      (%group-commit-worker
                                       tx worker per-thread lock box)))))))
             (mapc #'bt:join-thread workers))
           (is (null (cdr box)) "~A" (cdr box))
           (is (= (* threads per-thread) (length (car box))))
           ;; Every transaction id unique and consecutive from 1.
           (let ((ids (sort (mapcar #'kairos/transactor:basis-tx-id
                                    (car box))
                            #'<)))
             (is (equal (loop for id from 1 to (* threads per-thread)
                              collect id)
                        ids)))
           ;; The WAL holds every transaction.
           (is (= (* threads per-thread)
                  (length (kairos/storage/wal:wal-read wal))))
           ;; The final basis sees every datom.
           (is (= (* threads per-thread)
                  (length (kairos/transactor:view-scan-datoms
                           (kairos/transactor:transactor-db tx)))))
           (kairos/storage/wal:wal-close wal))
      (uiop:delete-file-if-exists path))))

(test group-commit-durability-replay
  "After concurrent group commits, a fresh transactor on the same WAL
replays every transaction."
  (let ((path "/tmp/test-group-commit-replay.log"))
    (uiop:delete-file-if-exists path)
    (unwind-protect
         (let* ((wal (kairos/storage/wal:make-wal path))
                (tx (kairos/transactor:make-transactor :wal wal
                                                       :schema (make-test-schema))))
           (let ((threads
                   (loop for i below 4
                         collect (let ((id i))
                                   (bt:make-thread
                                    (lambda ()
                                      (kairos/transactor:transact
                                       tx (list (kairos/datom:make-datom id :person/age id)))))))))
             (mapc #'bt:join-thread threads))
           (kairos/storage/wal:wal-close wal)
           ;; Reopen and replay.
           (let* ((wal2 (kairos/storage/wal:make-wal path))
                  (tx2 (kairos/transactor:make-transactor :wal wal2
                                                          :schema (make-test-schema))))
             (is (= 4 (kairos/transactor:db-latest-tx
                       (kairos/transactor:transactor-db tx2))))
             (is (= 4 (length (kairos/transactor:view-scan-datoms
                               (kairos/transactor:transactor-db tx2)))))
             (kairos/storage/wal:wal-close wal2)))
      (uiop:delete-file-if-exists path))))

(test group-commit-validation-error-isolated
  "A submitter whose datoms fail validation gets the error in its own
thread; concurrent valid transactions commit regardless."
  (let ((path "/tmp/test-group-commit-validation.log"))
    (uiop:delete-file-if-exists path)
    (unwind-protect
         (let* ((wal (kairos/storage/wal:make-wal path))
                (tx (kairos/transactor:make-transactor :wal wal
                                                       :schema (make-test-schema)))
                (bad-error nil)
                (good-error nil))
           (let ((bad (bt:make-thread
                        (lambda ()
                          (handler-case
                              (kairos/transactor:transact
                               tx (list (kairos/datom:make-datom 1 :no/such-attr "x")))
                            (error (e) (setf bad-error e))))))
                 (good (bt:make-thread
                         (lambda ()
                           (handler-case
                               (kairos/transactor:transact
                                tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
                             (error (e) (setf good-error e)))))))
             (bt:join-thread bad)
             (bt:join-thread good))
           (is-true bad-error)
           (is-false good-error)
           ;; Only the valid transaction is in the WAL.
           (is (= 1 (length (kairos/storage/wal:wal-read wal))))
           (kairos/storage/wal:wal-close wal))
      (uiop:delete-file-if-exists path))))

(test group-commit-disabled-direct-path
  "MAKE-TRANSACTOR :GROUP-COMMIT NIL keeps the direct one-fsync path."
  (let ((path "/tmp/test-group-commit-disabled.log"))
    (uiop:delete-file-if-exists path)
    (unwind-protect
         (let* ((wal (kairos/storage/wal:make-wal path))
                (tx (kairos/transactor:make-transactor :wal wal
                                                       :schema (make-test-schema)
                                                       :group-commit nil)))
           (is-false (kairos/transactor:transactor-group-commit-p tx))
           (let ((view (kairos/transactor:transact
                        tx (list (kairos/datom:make-datom 1 :person/name "Alice")))))
             (is (eq view (kairos/transactor:transactor-db tx)))
             (is (= 1 (length (kairos/storage/wal:wal-read wal)))))
           (kairos/storage/wal:wal-close wal))
      (uiop:delete-file-if-exists path))))

;; ── Tempids and tx listeners (Phase 11 P6) ──

(test tempid-allocates-and-resolves
  "TRANSACT with a tempid entity allocates a real id, returns the
mapping as its second value, and the data lands under the allocated
id."
  (let ((tx (make-test-transactor)))
    (multiple-value-bind (view tempids)
        (kairos/transactor:transact
         tx (list (kairos/datom:make-datom "alice" :person/name "Alice")))
      (is (= 1 (length tempids)))
      (let ((id (cdr (first tempids))))
        (is (integerp id))
        (is (= 1 (length (kairos/transactor:view-lookup-entity view id))))
        (is (string= "Alice"
                     (kairos/datom:datom-v
                      (first (kairos/transactor:view-lookup-entity view id)))))))))

(test tempid-ref-values-resolve
  "A ref value naming a tempid resolves to the same allocated id as
its entity position: the graph connects."
  (let ((tx (kairos/transactor:make-transactor
             :schema (kairos/schema:make-schema
                      (make-instance 'kairos/schema:attribute
                        :name :person/name :type kairos/schema:+type-string+
                        :cardinality kairos/schema:+card-one+)
                      (make-instance 'kairos/schema:attribute
                        :name :person/employer :type kairos/schema:+type-ref+
                        :cardinality kairos/schema:+card-one+)))))
    (multiple-value-bind (view tempids)
        (kairos/transactor:transact
         tx (list (kairos/datom:make-datom "acme" :person/name "Acme")
                  (kairos/datom:make-datom "alice" :person/name "Alice")
                  (kairos/datom:make-datom "alice" :person/employer "acme")))
      (is (= 2 (length tempids)))
      (let ((acme-id (cdr (assoc "acme" tempids :test #'equal)))
            (alice-id (cdr (assoc "alice" tempids :test #'equal))))
        ;; The ref value resolved to acme's id, not the string.
        (let ((datoms (kairos/transactor:view-lookup-entity view alice-id)))
          (is (find acme-id datoms :key #'kairos/datom:datom-v)))))))

(test tempids-monotonic-across-transactions
  "Allocation is monotonic: the second transaction's tempid gets the
next id."
  (let ((tx (make-test-transactor)))
    (multiple-value-bind (_ t1)
        (kairos/transactor:transact
         tx (list (kairos/datom:make-datom "a" :person/name "A")))
      (declare (ignore _))
      (multiple-value-bind (_ t2)
          (kairos/transactor:transact
           tx (list (kairos/datom:make-datom "b" :person/name "B")))
        (declare (ignore _))
        (is (= (1+ (cdr (first t1))) (cdr (first t2))))))))

(test tempids-seeded-from-wal-replay
  "After WAL replay, allocation starts above the highest replayed
entity id."
  (let ((path "/tmp/test-tempid-replay.log"))
    (uiop:delete-file-if-exists path)
    (unwind-protect
         (let* ((wal (kairos/storage/wal:make-wal path))
                (tx (kairos/transactor:make-transactor
                     :wal wal :schema (make-test-schema))))
           (kairos/transactor:transact
            tx (list (kairos/datom:make-datom 100 :person/name "Handpicked")))
           (kairos/storage/wal:wal-close wal)
           ;; Reopen: replay seeds the counter above 100.
           (let* ((wal2 (kairos/storage/wal:make-wal path))
                  (tx2 (kairos/transactor:make-transactor
                        :wal wal2 :schema (make-test-schema))))
             (is (> (kairos/transactor:transactor-next-entity-id tx2) 100))
             (multiple-value-bind (view tempids)
                 (kairos/transactor:transact
                  tx2 (list (kairos/datom:make-datom "fresh" :person/name "F")))
               (declare (ignore view))
               (is (> (cdr (first tempids)) 100)))
             (kairos/storage/wal:wal-close wal2)))
      (uiop:delete-file-if-exists path))))

(test tempids-through-group-commit
  "Tempids resolve through the group-commit path too, each
concurrent submitter getting its own mapping."
  (let ((tx (make-test-transactor))
        (box (cons nil nil))
        (lock (bt:make-lock)))
    (let ((threads
            (loop for i below 4
                  for tag = (format nil "t-~A" i)
                  collect (bt:make-thread
                           (lambda ()
                             (multiple-value-bind (view tempids)
                                 (kairos/transactor:transact
                                  tx (list (kairos/datom:make-datom
                                            tag :person/age i)))
                               (declare (ignore view))
                               (bt:with-lock-held (lock)
                                 (push tempids (car box)))))))))
      (mapc #'bt:join-thread threads))
    ;; Four transactions, four mappings, no shared id.
    (is (= 4 (length (car box))))
    (let ((ids (mapcar #'cdr (apply #'append (car box)))))
      (is (= 4 (length (remove-duplicates ids)))))))

(test tx-listener-fires-after-commit
  "ADD-TX-LISTENER: the listener receives (TX-ID DATOMS VIEW) after
each commit; REMOVE-TX-LISTENER stops it."
  (let ((tx (make-test-transactor))
        (received '()))
    (let ((listener (lambda (tx-id datoms view)
                      (declare (ignore view))
                      (push (cons tx-id (length datoms)) received))))
      (kairos/transactor:add-tx-listener tx listener)
      (kairos/transactor:transact
       tx (list (kairos/datom:make-datom 1 :person/name "Alice")))
      (kairos/transactor:transact
       tx (list (kairos/datom:make-datom 2 :person/name "Bob")))
      (is (= 2 (length received)))
      (is (= 1 (cdar received)))
      (kairos/transactor:remove-tx-listener tx listener)
      (kairos/transactor:transact
       tx (list (kairos/datom:make-datom 3 :person/name "Carol")))
      (is (= 2 (length received))))))

(test tx-listener-error-contained
  "A listener that errors neither breaks the commit nor stops the
other listeners."
  (let ((tx (make-test-transactor))
        (ok-received 0))
    (kairos/transactor:add-tx-listener tx (lambda (&rest _) (error "boom")))
    (kairos/transactor:add-tx-listener
     tx (lambda (&rest _) (declare (ignore _)) (incf ok-received)))
    (let ((view (kairos/transactor:transact
                 tx (list (kairos/datom:make-datom 1 :person/name "A")))))
      (is (= 1 (length (kairos/transactor:view-lookup-entity view 1))))
      (is (= 1 ok-received)))))

;; ── Pull, explain, fulltext (Phase 11 P6) ──

(defun make-pull-schema ()
  (kairos/schema:make-schema
   (make-instance 'kairos/schema:attribute
     :name :person/name :type kairos/schema:+type-string+
     :cardinality kairos/schema:+card-one+)
   (make-instance 'kairos/schema:attribute
     :name :company/name :type kairos/schema:+type-string+
     :cardinality kairos/schema:+card-one+)
   (make-instance 'kairos/schema:attribute
     :name :person/employer :type kairos/schema:+type-ref+
     :cardinality kairos/schema:+card-one+)))

(defun make-pull-db ()
  (let ((tx (kairos/transactor:make-transactor :schema (make-pull-schema))))
    (kairos/transactor:transact
     tx (list (kairos/datom:make-datom 100 :company/name "Acme")))
    (kairos/transactor:transact
     tx (list (kairos/datom:make-datom 1 :person/name "Alice")
              (kairos/datom:make-datom 1 :person/employer 100)))
    tx))

(test pull-star-returns-all-attributes
  "PULL with :* returns every attribute as a flat plist."
  (let ((view (kairos/transactor:transactor-db (make-pull-db))))
    (let ((result (kairos/transactor:view-pull view 1 :*)))
      (is (equal '(:person/name "Alice" :person/employer 100) result)))))

(test pull-pattern-selects-attributes
  "PULL with a pattern list returns only the named attributes."
  (let ((view (kairos/transactor:transactor-db (make-pull-db))))
    (let ((result (kairos/transactor:view-pull
                   view 1 '(:person/name))))
      (is (equal '(:person/name "Alice") result)))))

(test pull-nested-refs
  "PULL follows ref values into nested plists."
  (let ((view (kairos/transactor:transactor-db (make-pull-db))))
    (let ((result (kairos/transactor:view-pull
                   view 1 '((:person/employer :*)))))
      (is (equal '(:person/employer ((:company/name "Acme"))) result)))))

(test pull-reverse-refs
  "PULL with :ns/_attr finds the entities referencing this one."
  (let ((view (kairos/transactor:transactor-db (make-pull-db))))
    (let ((result (kairos/transactor:view-pull
                   view 100 '(:company/name :person/_employer))))
      (is (equal '(:company/name
                   "Acme"
                   :person/_employer
                   ((:person/name "Alice" :person/employer 100)))
                 result)))))

(test explain-returns-the-plan
  "EXPLAIN-QUERY returns the optimized plan: the join tree with its
scans, not results."
  (let* ((tx (make-test-transactor))
         (plan (kairos/query/executor:explain-query
                '(q :select (?name)
                    :where ((?p :person/name ?name)
                            (> ?age 25)))
                :db (kairos/transactor:transactor-db tx))))
    (is (kairos/query/compiler:query-plan-p plan))))

(test q-explain-through-the-macro
  "The Q macro's :EXPLAIN T routes to the plan."
  (let ((tx (make-test-transactor)))
    (kairos/api:with-db (:memory
                         :schema (make-test-schema))
      (kairos/api:transact
       (list (kairos/datom:make-datom 1 :person/name "Alice")))
      (let ((plan (kairos/api:q :select (?name)
                                :where ((?p :person/name ?name))
                                :explain t)))
        (is (kairos/query/compiler:query-plan-p plan))))))

(test fulltext-indexes-and-searches
  "String values index by word; FULLTEXT-SEARCH intersects the
entity sets for every query word."
  (let ((tx (kairos/transactor:make-transactor :schema (make-test-schema))))
    (kairos/transactor:transact
     tx (list (kairos/datom:make-datom 1 :person/name "Alice Smith")
              (kairos/datom:make-datom 2 :person/name "Bob Smith")))
    (let ((view (kairos/transactor:transactor-db tx)))
      ;; One word: both Smiths.
      (is (= 2 (length (kairos/transactor:fulltext-search view "smith"))))
      ;; Both words: only Alice.
      (is (equal '(1) (kairos/transactor:fulltext-search
                       view '("alice" "smith"))))
      ;; Attribute filter.
      (is (= 2 (length (kairos/transactor:fulltext-search
                        view "smith" :attribute :person/name)))))))

(test fulltext-retraction-removes
  "A retraction drops the entity from the word sets."
  (let ((tx (kairos/transactor:make-transactor :schema (make-test-schema))))
    (kairos/transactor:transact
     tx (list (kairos/datom:make-datom 1 :person/name "Unique Words")))
    (kairos/transactor:transact
     tx (list (kairos/datom:make-datom 1 :person/name "Unique Words" 0 nil)))
    (is (null (kairos/transactor:fulltext-search
               (kairos/transactor:transactor-db tx) "unique")))))

(test fulltext-as-of-search
  "An as-of view searches the words visible at that transaction."
  (let ((tx (kairos/transactor:make-transactor :schema (make-test-schema))))
    (kairos/transactor:transact
     tx (list (kairos/datom:make-datom 1 :person/name "Alice Words")))
    (let ((before (kairos/transactor:transactor-db tx)))
      (kairos/transactor:transact
       tx (list (kairos/datom:make-datom 2 :person/name "Bob Words")))
      ;; As of tx 1: only Alice's words are searchable.
      (let ((as-of (kairos/transactor:db-as-of before 1)))
        (is (equal '(1) (kairos/transactor:fulltext-search
                         as-of "words")))
        (is (null (kairos/transactor:fulltext-search as-of "bob")))))))
