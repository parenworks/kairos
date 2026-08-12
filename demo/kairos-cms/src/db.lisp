;;;; demo/kairos-cms/src/db.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Database initialization and access for the CMS.

(in-package #:kairos-cms/db)

(defvar *transactor* nil
  "The Kairos transactor for the CMS.")

(defvar *block-store* nil
  "The block store for binary content (images).")

(defvar *data-dir* nil
  "Filesystem directory for persistent storage.")

(defun init-db (&key (data-dir "/tmp/kairos-cms"))
  "Initialize the CMS database with a file-backed block store and WAL.
DATA-DIR is the directory for database files."
  (ensure-directories-exist data-dir)
  (setf *data-dir* (pathname data-dir))
  (setf *block-store*
        (kairos/storage/block:make-file-block-store
         (merge-pathnames "blocks/" *data-dir*)))
  (let* ((schema (kairos-cms/schema:make-cms-schema))
         (wal-path (merge-pathnames "wal.log" *data-dir*))
         (wal (kairos/storage/wal:make-wal wal-path)))
    (setf *transactor* (kairos/transactor:make-transactor
                        :wal wal :schema schema))
    *transactor*))

(defun init-memory-db ()
  "Initialize the CMS with an in-memory database (for development/testing)."
  (setf *data-dir* nil)
  (setf *block-store* (kairos/storage/block:make-memory-block-store))
  (let* ((schema (kairos-cms/schema:make-cms-schema)))
    (setf *transactor* (kairos/transactor:make-transactor :schema schema)))
  *transactor*)

(defun get-db ()
  "Return the current database view."
  (unless *transactor*
    (error "CMS database not initialized. Call INIT-DB or INIT-MEMORY-DB first."))
  (kairos/transactor:transactor-db *transactor*))

(defun transact (datoms)
  "Transact DATOMS against the CMS transactor."
  (unless *transactor*
    (error "CMS database not initialized."))
  (kairos/transactor:transact *transactor* datoms))
