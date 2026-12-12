;;;; tests/backup.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Tests for backup and restore utilities.

(in-package #:kairos/tests/backup)

(def-suite :kairos/backup
  :description "Backup and restore tests."
  :in :kairos)

(in-suite :kairos/backup)

(defun make-backup-test-schema ()
  "Schema for backup tests."
  (kairos/schema:make-schema
   (make-instance 'kairos/schema:attribute
                  :name :person/name :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+)
   (make-instance 'kairos/schema:attribute
                  :name :person/age :type kairos/schema:+type-integer+
                  :cardinality kairos/schema:+card-one+)))

(defun make-backup-test-transactor (&optional wal-path)
  "Create a transactor with test data."
  (when wal-path
    (uiop:delete-file-if-exists wal-path))
  (let* ((schema (make-backup-test-schema))
         (tx (kairos/transactor:make-transactor
              :schema schema
              :wal (when wal-path (make-wal wal-path)))))
    (kairos/transactor:transact tx (list (make-datom 1 :person/name "Alice")))
    (kairos/transactor:transact tx (list (make-datom 2 :person/name "Bob")))
    (kairos/transactor:transact tx (list (make-datom 1 :person/age 30)))
    tx))

(test backup-and-restore-schema
  "Backup and restore preserves the schema."
  (let ((backup-path (merge-pathnames "test-backup-schema.kdb"
                                       uiop:*temporary-directory*))
        (wal-path (merge-pathnames "test-backup-schema.log"
                                   uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           (let ((tx (make-backup-test-transactor wal-path)))
             (kairos/storage/wal:wal-close (kairos/transactor:transactor-wal tx))
             (kairos/backup:backup-to-file tx backup-path))
           (multiple-value-bind (tx store)
               (kairos/backup:restore-from-file backup-path)
             (declare (ignore store))
             (let ((schema (kairos/transactor:transactor-schema tx)))
               (is-true (kairos/schema:schema-attribute schema :person/name))
               (is-true (kairos/schema:schema-attribute schema :person/age)))))
      (uiop:delete-file-if-exists backup-path)
      (uiop:delete-file-if-exists wal-path))))

(test backup-and-restore-data
  "Backup and restore preserves transaction data."
  (let ((backup-path (merge-pathnames "test-backup-data.kdb"
                                       uiop:*temporary-directory*))
        (wal-path (merge-pathnames "test-backup-data.log"
                                   uiop:*temporary-directory*))
        (restore-wal-path (merge-pathnames "test-restore-data.log"
                                           uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           (let ((tx (make-backup-test-transactor wal-path)))
             (kairos/storage/wal:wal-close (kairos/transactor:transactor-wal tx))
             (kairos/backup:backup-to-file tx backup-path))
           (multiple-value-bind (tx store)
               (kairos/backup:restore-from-file
                backup-path
                :wal-path restore-wal-path)
             (declare (ignore store))
             (wal-close (transactor-wal tx))
             (let ((db (kairos/transactor:transactor-db tx)))
               (is (>= (kairos/transactor:db-latest-tx db) 3))
               (let ((alice (kairos/transactor:view-lookup-entity db 1)))
                 (is-true alice)
                 (is-true (find-if (lambda (d)
                                     (and (stringp (kairos/datom:datom-v d))
                                          (string= "Alice" (kairos/datom:datom-v d))))
                                   alice))
                 (is-true (find-if (lambda (d)
                                     (and (integerp (kairos/datom:datom-v d))
                                          (= 30 (kairos/datom:datom-v d))))
                                   alice))))
             (let ((bob (kairos/transactor:view-lookup-entity
                         (kairos/transactor:transactor-db tx) 2)))
               (is-true bob)
               (is-true (find-if (lambda (d)
                                   (and (stringp (kairos/datom:datom-v d))
                                        (string= "Bob" (kairos/datom:datom-v d))))
                                 bob))))))
      (uiop:delete-file-if-exists backup-path)
      (uiop:delete-file-if-exists wal-path)
      (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path restore-wal-path))
      (uiop:delete-file-if-exists restore-wal-path)))

(test backup-with-block-store
  "Backup includes blocks from the block store."
  (let ((backup-path (merge-pathnames "test-backup-blocks.kdb"
                                       uiop:*temporary-directory*))
        (wal-path (merge-pathnames "test-backup-blocks.log"
                                   uiop:*temporary-directory*))
        (block-dir (merge-pathnames "test-backup-blocks-dir/"
                                    uiop:*temporary-directory*))
        (restore-block-dir (merge-pathnames "test-restore-blocks-dir/"
                                            uiop:*temporary-directory*))
        (restore-wal-path (merge-pathnames "test-restore-blocks.log"
                                           uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           (uiop:delete-directory-tree block-dir :if-does-not-exist :ignore :validate t)
           (uiop:delete-directory-tree restore-block-dir :if-does-not-exist :ignore :validate t)
           (let* ((store (make-file-block-store block-dir))
                  (data1 (make-array 4 :element-type '(unsigned-byte 8)
                                     :initial-contents #(1 2 3 4)))
                  (data2 (make-array 3 :element-type '(unsigned-byte 8)
                                     :initial-contents #(10 20 30))))
             (block-store-put store data1)
             (block-store-put store data2)
             (let ((tx (make-backup-test-transactor wal-path)))
               (kairos/storage/wal:wal-close (kairos/transactor:transactor-wal tx))
               (kairos/backup:backup-to-file tx backup-path :block-store store)))
           ;; Restore
           (multiple-value-bind (tx store)
               (kairos/backup:restore-from-file
                backup-path
                :block-store-dir restore-block-dir
                :wal-path restore-wal-path)
             (wal-close (transactor-wal tx))
             (is (= 2 (length (block-store-list store))))
             ;; Verify block data is preserved
             (let ((blocks (block-store-list store)))
               (is-true (find-if
                          (lambda (id)
                            (equalp (make-array 4 :element-type '(unsigned-byte 8)
                                                :initial-contents #(1 2 3 4))
                                    (block-store-get store id)))
                          blocks)))))
      (uiop:delete-file-if-exists backup-path)
      (uiop:delete-file-if-exists wal-path)
      (uiop:delete-file-if-exists restore-wal-path)
      (uiop:delete-file-if-exists (kairos/checkpoint:checkpoint-path restore-wal-path))
      (uiop:delete-directory-tree block-dir :if-does-not-exist :ignore :validate t)
      (uiop:delete-directory-tree restore-block-dir :if-does-not-exist :ignore :validate t))))

(test backup-file-format
  "Backup file starts with the correct magic and version."
  (let ((backup-path (merge-pathnames "test-backup-format.kdb"
                                       uiop:*temporary-directory*))
        (wal-path (merge-pathnames "test-backup-format.log"
                                   uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           (let ((tx (make-backup-test-transactor wal-path)))
             (kairos/storage/wal:wal-close (kairos/transactor:transactor-wal tx))
             (kairos/backup:backup-to-file tx backup-path))
           ;; Check magic and version
           (with-open-file (in backup-path :element-type '(unsigned-byte 8))
             (let ((magic (kairos/backup::read-uint32 in))
                   (version (kairos/backup::read-uint32 in)))
               (is (= magic kairos/backup:+backup-magic+))
               (is (= version kairos/backup:+backup-version+)))))
      (uiop:delete-file-if-exists backup-path)
      (uiop:delete-file-if-exists wal-path))))

(test legacy-archive-with-original-wal-framing
  (uiop:with-temporary-file (:pathname path :stream out :element-type '(unsigned-byte 8))
    (let* ((schema (conspack:encode (kairos/checkpoint::encode-schema-for-checkpoint
                                     (make-backup-test-schema))))
           (record (kairos/storage/wal::encode-tx-record
                    (kairos/storage/wal::make-tx-record
                     :id 1 :datoms (vector (make-datom 1 :person/name "Legacy"))))))
      (kairos/checkpoint::write-uint32 out +backup-magic+)
      (kairos/checkpoint::write-uint32 out 1)
      (kairos/checkpoint::write-uint64 out (length schema))
      (write-sequence schema out)
      (kairos/checkpoint::write-uint64 out (+ 4 (length record)))
      (kairos/checkpoint::write-uint32 out (length record))
      (write-sequence record out)
      (kairos/checkpoint::write-uint64 out 0))
    :close-stream
    (let ((tx (restore-from-file path)))
      (is (equal "Legacy" (getf (view-pull (transactor-db tx) 1) :person/name))))))

(test backup-damage-rejected-before-restore
  (uiop:with-temporary-file (:pathname path)
    (let ((tx (make-backup-test-transactor)))
      (backup-to-file tx path)
      (is (= 3 (db-basis (restore-from-file path))))
      (with-open-file (out path :direction :output :if-exists :append :element-type '(unsigned-byte 8))
        (write-byte 0 out))
      (signals error (restore-from-file path)))))
