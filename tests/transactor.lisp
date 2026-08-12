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
