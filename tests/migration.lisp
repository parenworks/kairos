;;;; tests/migration.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Tests for schema migration tooling.

(in-package #:kairos/tests/migration)

(def-suite :kairos/migration
  :description "Schema migration tests."
  :in :kairos)

(in-suite :kairos/migration)

(defun make-migration-test-schema ()
  "Schema for migration tests."
  (kairos/schema:make-schema
   (make-instance 'kairos/schema:attribute
                  :name :person/name
                  :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+)
   (make-instance 'kairos/schema:attribute
                  :name :person/age
                  :type kairos/schema:+type-integer+
                  :cardinality kairos/schema:+card-one+)))

(defun make-migration-test-transactor ()
  "Create a transactor with test data."
  (let* ((schema (make-migration-test-schema))
         (tx (kairos/transactor:make-transactor :schema schema)))
    (kairos/transactor:transact tx (list (make-datom 1 :person/name "Alice")))
    (kairos/transactor:transact tx (list (make-datom 1 :person/age 30)))
    (kairos/transactor:transact tx (list (make-datom 2 :person/name "Bob")))
    tx))

(test durable-rename-and-recovery
  (uiop:with-temporary-file (:pathname path :type "log")
    (let* ((checkpoint (kairos/checkpoint:checkpoint-path path))
           (schema (make-migration-test-schema))
           (tx (make-transactor :schema schema :wal (kairos/storage/wal:make-wal path)))
           (rename (make-rename-attribute-migration :rename "Rename" :person/name :person/full-name)))
      (assert (not (probe-file checkpoint)))
      (unwind-protect
           (progn
             (transact tx (list (make-datom 1 :person/name "Alice")))
             (let ((old (transactor-full-db tx)))
               (is-true (apply-migration tx rename))
               (is-true (schema-attribute (basis-schema old) :person/name))
               (is-false (schema-attribute (basis-schema old) :person/full-name)))
             (transact tx (list (make-datom 1 :person/full-name "Ally")))
             (kairos/storage/wal:wal-close (transactor-wal tx))
             (setf tx (kairos/checkpoint:make-transactor-with-checkpoint path))
             (is-false (apply-migration tx rename))
             (is (= 4 (db-basis tx)))
             (is (equal "Ally" (getf (view-pull (transactor-db tx) 1) :person/full-name))))
        (kairos/storage/wal:wal-close (transactor-wal tx))
        (uiop:delete-file-if-exists checkpoint)))))

(test add-attribute-migration
  "Adding a new attribute via migration."
  (let ((tx (make-migration-test-transactor)))
    (let ((m (kairos/migration:make-add-attribute-migration
              :add-email
              "Add email attribute"
              (make-instance 'kairos/schema:attribute
                             :name :person/email
                             :type kairos/schema:+type-string+
                             :cardinality kairos/schema:+card-one+))))
      (is-true (kairos/migration:apply-migration tx m))
      ;; Attribute should now exist
      (is-true (kairos/schema:schema-attribute
                (kairos/transactor:transactor-schema tx)
                :person/email))
      ;; Re-applying should be a no-op
      (is-false (kairos/migration:apply-migration tx m))
      ;; Migration should be recorded
      (is-true (kairos/migration:migration-applied-p tx :add-email)))))

(test remove-attribute-migration
  "Removing an attribute via migration."
  (let ((tx (make-migration-test-transactor)))
    (let ((m (kairos/migration:make-remove-attribute-migration
              :remove-age
              "Remove age attribute"
              :person/age)))
      (is-true (kairos/migration:apply-migration tx m))
      ;; Attribute should be gone
      (is-false (kairos/schema:schema-attribute
                 (kairos/transactor:transactor-schema tx)
                 :person/age))
      ;; Migration should be recorded
      (is-true (kairos/migration:migration-applied-p tx :remove-age)))))

(test rename-attribute-migration
  "Renaming an attribute via migration backfills data."
  (let ((tx (make-migration-test-transactor)))
    (let ((m (kairos/migration:make-rename-attribute-migration
              :rename-name-to-fullname
              "Rename :person/name to :person/full-name"
              :person/name
              :person/full-name)))
      (is-true (kairos/migration:apply-migration tx m))
      ;; New attribute should exist
      (is-true (kairos/schema:schema-attribute
                (kairos/transactor:transactor-schema tx)
                :person/full-name))
      ;; Old attribute should be gone
      (is-false (kairos/schema:schema-attribute
                 (kairos/transactor:transactor-schema tx)
                 :person/name))
      ;; Data should be backfilled
      (let ((db (kairos/transactor:transactor-db tx)))
        (let ((alice (kairos/transactor:view-lookup-entity db 1)))
          (is-true (find-if (lambda (d)
                              (and (eq (kairos/datom:datom-a d) :person/full-name)
                                   (stringp (kairos/datom:datom-v d))
                                   (string= "Alice" (kairos/datom:datom-v d))))
                            alice)))))))

(test backfill-migration
  "Backfill migration transforms existing values."
  (let ((tx (make-migration-test-transactor)))
    ;; Add email attribute first
    (kairos/migration:apply-migration tx
      (kairos/migration:make-add-attribute-migration
       :add-email
       "Add email"
       (make-instance 'kairos/schema:attribute
                      :name :person/email
                      :type kairos/schema:+type-string+
                      :cardinality kairos/schema:+card-one+)))
    ;; Set some emails
    (kairos/transactor:transact tx (list (make-datom 1 :person/email "alice@example.com")))
    (kairos/transactor:transact tx (list (make-datom 2 :person/email "bob@example.com")))
    ;; Verify emails were stored
    (let ((db (kairos/transactor:transactor-db tx)))
      (let ((email-datoms (kairos/transactor:view-lookup-attribute db :person/email)))
        (is (= 2 (length email-datoms)))))
    ;; Backfill: uppercase all emails
    (let ((m (kairos/migration:make-backfill-migration
              :uppercase-emails
              "Uppercase all email addresses"
              :person/email
              (lambda (v) (string-upcase v)))))
      (is-true (kairos/migration:apply-migration tx m))
      (let ((db (kairos/transactor:transactor-db tx)))
        (let ((alice (kairos/transactor:view-lookup-entity db 1)))
          (is-true alice)
          (is-true (find-if (lambda (d)
                              (and (eq (kairos/datom:datom-a d) :person/email)
                                   (stringp (kairos/datom:datom-v d))
                                   (string= "ALICE@EXAMPLE.COM"
                                            (kairos/datom:datom-v d))))
                            alice)))))))

(test apply-migrations-in-order
  "Multiple migrations are applied in order."
  (let ((tx (make-migration-test-transactor)))
    (let ((migrations
            (list
             (kairos/migration:make-add-attribute-migration
              :add-email
              "Add email"
              (make-instance 'kairos/schema:attribute
                             :name :person/email
                             :type kairos/schema:+type-string+
                             :cardinality kairos/schema:+card-one+))
             (kairos/migration:make-add-attribute-migration
              :add-phone
              "Add phone"
              (make-instance 'kairos/schema:attribute
                             :name :person/phone
                             :type kairos/schema:+type-string+
                             :cardinality kairos/schema:+card-one+)))))
      (is (= 2 (kairos/migration:apply-migrations tx migrations)))
      ;; Both attributes should exist
      (is-true (kairos/schema:schema-attribute
                (kairos/transactor:transactor-schema tx)
                :person/email))
      (is-true (kairos/schema:schema-attribute
                (kairos/transactor:transactor-schema tx)
                :person/phone))
      ;; Re-applying should apply 0
      (is (= 0 (kairos/migration:apply-migrations tx migrations))))))

(test applied-migrations-list
  "List of applied migrations is correct."
  (let ((tx (make-migration-test-transactor)))
    (kairos/migration:apply-migration tx
      (kairos/migration:make-add-attribute-migration
       :add-email
       "Add email"
       (make-instance 'kairos/schema:attribute
                      :name :person/email
                      :type kairos/schema:+type-string+
                      :cardinality kairos/schema:+card-one+)))
    (kairos/migration:apply-migration tx
      (kairos/migration:make-add-attribute-migration
       :add-phone
       "Add phone"
       (make-instance 'kairos/schema:attribute
                      :name :person/phone
                      :type kairos/schema:+type-string+
                      :cardinality kairos/schema:+card-one+)))
    (let ((applied (kairos/migration:applied-migrations tx)))
      (is (member :add-email applied))
      (is (member :add-phone applied))
      (is (= 2 (length applied))))))
