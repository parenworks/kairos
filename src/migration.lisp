;;;; src/migration.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Schema migration tooling for Kairos.
;;;;
;;;; Schema migrations allow evolving the database schema over time.
;;;; Each migration is a named operation that can:
;;;;   - Register new attributes
;;;;   - Unregister deprecated attributes
;;;;   - Rename attributes
;;;;   - Change attribute properties (type, cardinality, uniqueness)
;;;;   - Backfill data (transform existing datoms)
;;;;
;;;; Migrations are tracked in the WAL and applied transactionally.
;;;; A migration history is maintained so that migrations are only
;;;; applied once.

(in-package #:kairos/migration)

(defstruct migration
  "A schema migration operation.
NAME is a unique identifier for the migration.
DESCRIPTION is a human-readable description.
UP is a function (transactor) => void that applies the migration.
DOWN is a function (transactor) => void that reverts it (optional)."
  (name nil :type symbol :read-only t)
  (description "" :type string :read-only t)
  (up nil :type (or function null) :read-only t)
  (down nil :type (or function null) :read-only t))

(defparameter *migration-history-attribute* :kairos/migration
  "Attribute name used to track applied migrations in the database.")

(defun make-add-attribute-migration (name description attribute)
  "Create a migration that adds a new ATTRIBUTE to the schema.
ATTRIBUTE is an ATTRIBUTE instance."
  (make-migration
   :name name
   :description description
   :up (lambda (tx)
         (declare (type kairos/transactor:transactor tx))
         (let ((schema (kairos/transactor:transactor-schema tx)))
           (kairos/schema:register-attribute schema attribute)
           ;; Record the migration in the DB
           (kairos/transactor:transact
            tx
            (list (kairos/datom:make-datom
                   (migrate-entity-id tx)
                   *migration-history-attribute*
                   (symbol-name name))))))))

(defun make-remove-attribute-migration (name description attribute-name)
  "Create a migration that removes an attribute from the schema."
  (make-migration
   :name name
   :description description
   :up (lambda (tx)
         (declare (type kairos/transactor:transactor tx))
         (let ((schema (kairos/transactor:transactor-schema tx)))
           (kairos/schema:unregister-attribute schema attribute-name)
           (kairos/transactor:transact
            tx
            (list (kairos/datom:make-datom
                   (migrate-entity-id tx)
                   *migration-history-attribute*
                   (symbol-name name))))))))

(defun make-rename-attribute-migration (name description old-name new-name)
  "Create a migration that renames an attribute from OLD-NAME to NEW-NAME.
This re-registers the attribute under the new name and backfills all
existing datoms with the new attribute name."
  (make-migration
   :name name
   :description description
   :up (lambda (tx)
         (declare (type kairos/transactor:transactor tx))
         (let* ((schema (kairos/transactor:transactor-schema tx))
                (old-attr (kairos/schema:schema-attribute schema old-name)))
           (when old-attr
             ;; Create new attribute with same properties but new name
             (kairos/schema:register-attribute
              schema
              (make-instance 'kairos/schema:attribute
                             :name new-name
                             :type (kairos/schema:attribute-type old-attr)
                             :cardinality (kairos/schema:attribute-cardinality old-attr)
                             :unique (kairos/schema:attribute-unique old-attr)
                             :indexed (kairos/schema:attribute-indexed old-attr)
                             :history (kairos/schema:attribute-history old-attr)
                             :doc (kairos/schema:attribute-doc old-attr)))
             ;; Backfill: find all datoms with old attribute and re-assert with new
             ;; Do this before unregistering the old attribute
             (let* ((db (kairos/transactor:transactor-db tx))
                    (old-datoms (kairos/transactor:view-lookup-attribute db old-name)))
               (dolist (d old-datoms)
                 (kairos/transactor:transact
                  tx
                  (list (kairos/datom:make-datom
                         (kairos/datom:datom-e d)
                         new-name
                         (kairos/datom:datom-v d))
                        (kairos/datom:make-datom
                         (kairos/datom:datom-e d)
                         old-name
                         (kairos/datom:datom-v d)
                         0 nil)))))
             ;; Remove old attribute after backfill
             (kairos/schema:unregister-attribute schema old-name)
             ;; Record migration
             (kairos/transactor:transact
              tx
              (list (kairos/datom:make-datom
                     (migrate-entity-id tx)
                     *migration-history-attribute*
                     (symbol-name name)))))))))

(defun make-backfill-migration (name description attribute-name transform-fn)
  "Create a migration that backfills data for ATTRIBUTE-NAME by applying
TRANSFORM-FN to each existing value.  TRANSFORM-FN takes the old value
and returns the new value."
  (make-migration
   :name name
   :description description
   :up (lambda (tx)
         (declare (type kairos/transactor:transactor tx))
         (let* ((db (kairos/transactor:transactor-db tx))
                (old-datoms (kairos/transactor:view-lookup-attribute db attribute-name)))
           (dolist (d old-datoms)
             (let ((new-value (funcall transform-fn (kairos/datom:datom-v d))))
               ;; Only assert the new value; apply-transaction will
               ;; automatically generate implicit retractions for
               ;; :card-one attributes.
               (kairos/transactor:transact
                tx
                (list (kairos/datom:make-datom
                       (kairos/datom:datom-e d)
                       attribute-name
                       new-value)))))
           (kairos/transactor:transact
            tx
            (list (kairos/datom:make-datom
                   (migrate-entity-id tx)
                   *migration-history-attribute*
                   (symbol-name name))))))))

(defun ensure-migration-history-attribute (transactor)
  "Ensure the migration history attribute exists in the schema.
This is called automatically before applying migrations."
  (let ((schema (kairos/transactor:transactor-schema transactor)))
    (unless (kairos/schema:schema-attribute schema *migration-history-attribute*)
      (kairos/schema:register-attribute
       schema
       (make-instance 'kairos/schema:attribute
                      :name *migration-history-attribute*
                      :type kairos/schema:+type-string+
                      :cardinality kairos/schema:+card-one+
                      :indexed t)))))

(defun apply-migration (transactor migration)
  "Apply MIGRATION to TRANSACTOR if it hasn't been applied already.
Returns T if the migration was applied, NIL if it was already applied."
  (ensure-migration-history-attribute transactor)
  (unless (migration-applied-p transactor (migration-name migration))
    (funcall (migration-up migration) transactor)
    t))

(defun apply-migrations (transactor migrations)
  "Apply a list of MIGRATIONS to TRANSACTOR in order.
Skips already-applied migrations.  Returns the number of migrations
actually applied."
  (let ((count 0))
    (dolist (m migrations)
      (when (apply-migration transactor m)
        (incf count)))
    count))

(defun migration-applied-p (transactor migration-name)
  "Return T if MIGRATION-NAME has been applied to TRANSACTOR."
  (let ((db (kairos/transactor:transactor-db transactor)))
    (let ((results (kairos/transactor:view-lookup-value
                    db
                    *migration-history-attribute*
                    (symbol-name migration-name))))
      (not (null results)))))

(defun applied-migrations (transactor)
  "Return a list of migration names that have been applied to TRANSACTOR."
  (let ((db (kairos/transactor:transactor-db transactor)))
    (let ((datoms (kairos/transactor:view-lookup-attribute
                   db
                   *migration-history-attribute*)))
      (mapcar (lambda (d)
                (intern (kairos/datom:datom-v d) :keyword))
              datoms))))

;; ── Helpers ──

(defvar *migrate-entity-counter* 1000000
  "Counter for generating unique entity IDs for migration metadata.
Uses high IDs to avoid colliding with user data.")

(defun migrate-entity-id (transactor)
  "Generate a unique entity ID for migration metadata.
Uses a high counter to avoid collisions with user data."
  (declare (ignore transactor))
  (incf *migrate-entity-counter*))

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'make-migration 'function)
      "Create a new MIGRATION struct with the given NAME, DESCRIPTION, UP, and DOWN.")

(setf (documentation 'migration-name 'function)
      "Return the unique symbol identifier of MIGRATION.")

(setf (documentation 'migration-description 'function)
      "Return the human-readable description string of MIGRATION.")
