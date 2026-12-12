;;;; src/backup.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Backup and restore utilities for Kairos databases.
;;;;
;;;; The backup format is a single file containing:
;;;;   [4-byte magic: "KDB1"]
;;;;   [4-byte version: 1]
;;;;   [8-byte schema-size] [schema bytes (cl-conspack)]
;;;;   [8-byte wal-size] [WAL bytes (raw file content)]
;;;;   [8-byte block-count] [for each block:
;;;;     [4-byte id-length] [id-hex-string]
;;;;     [8-byte data-length] [data bytes]]
;;;;
;;;; Backup captures the WAL (for transaction history) and all content-
;;;; addressed blocks (for segment/index data).  Restore recreates the
;;;; block store and WAL, then replays the WAL to rebuild indexes.

(in-package #:kairos/backup)

(defconstant +backup-magic+ #x4B444231  ; "KDB1"
  "Magic number identifying a Kairos backup file.")

(defconstant +backup-version+ 1
  "Backup format version.")

;; ── Backup ──

(defun backup-to-file (transactor path &key block-store)
  "Create a backup of TRANSACTOR's data at PATH.
If BLOCK-STORE is provided, its blocks are included in the backup.
If BLOCK-STORE is nil, only the WAL and schema are backed up. Version 1
requires a complete WAL. It cannot represent a checkpoint or an in-memory
database with committed data.

Returns the number of bytes written."
  (bt:with-lock-held ((kairos/transactor::transactor-lock transactor))
    ;; Check before opening the destination. After checkpoint rotation
    ;; even a perfectly readable WAL can be missing the entire history.
    (let ((wal (kairos/transactor:transactor-wal transactor)))
      (when (kairos/transactor::transactor-write-failure transactor)
        (error "Reopen the database before backing up an uncertain WAL."))
      (multiple-value-bind (records incomplete) (when wal (kairos/storage/wal:wal-read wal))
        (when (or incomplete
                  (/= (length records) (kairos/transactor:db-basis transactor))
                  (and records (/= 1 (kairos/storage/wal:tx-record-id (first records)))))
          (error "Backup v1 requires a complete WAL starting at transaction 1. Preserve the checkpoint and WAL together.")))
      (when (and wal (probe-file path)
                 (or (equal (truename path) (truename (kairos/storage/wal:wal-path wal)))
                     (equal (truename path)
                            (probe-file (kairos/checkpoint:checkpoint-path
                                         (kairos/storage/wal:wal-path wal))))))
        (error "Backup destination must not replace the WAL or checkpoint.")))
    (write-backup transactor path block-store)))

(defun write-backup (transactor path block-store)
  (let ((schema (kairos/transactor:transactor-schema transactor))
        (wal (kairos/transactor:transactor-wal transactor))
        (blocks (when block-store
                   (kairos/storage/block:block-store-list block-store)))
        (total-bytes 0))
    (kairos/checkpoint::with-durable-replacement (out path)
      ;; Magic
      (write-uint32 out +backup-magic+)
      (incf total-bytes 4)
      ;; Version
      (write-uint32 out +backup-version+)
      (incf total-bytes 4)
      ;; Schema (cl-conspack encoded)
      (let ((schema-bytes (conspack:encode (encode-schema-for-backup schema))))
        (write-uint64 out (length schema-bytes))
        (write-sequence schema-bytes out)
        (incf total-bytes (+ 8 (length schema-bytes))))
      ;; WAL (raw file content)
      (let ((wal-bytes (if (and wal (probe-file (kairos/storage/wal:wal-path wal)))
                           (read-file-bytes (kairos/storage/wal:wal-path wal))
                           (make-array 0 :element-type '(unsigned-byte 8)))))
        (write-uint64 out (length wal-bytes))
        (write-sequence wal-bytes out)
        (incf total-bytes (+ 8 (length wal-bytes))))
      ;; Blocks
      (let ((block-count (length blocks)))
        (write-uint64 out block-count)
        (incf total-bytes 8)
        (dolist (id blocks)
          (let* ((hex (kairos/storage/block:block-id-string id))
                 (hex-bytes (babel:string-to-octets hex :encoding :ascii))
                 (data (kairos/storage/block:block-store-get block-store id)))
            ;; Block ID (as hex string)
            (write-uint32 out (length hex-bytes))
            (write-sequence hex-bytes out)
            (incf total-bytes (+ 4 (length hex-bytes)))
            ;; Block data
            (write-uint64 out (length data))
            (write-sequence data out)
            (incf total-bytes (+ 8 (length data)))))))
    total-bytes))

;; ── Restore ──

(defun restore-from-file (path &key block-store-dir wal-path)
  "Restore a backup from PATH.
BLOCK-STORE-DIR specifies where to recreate the block store.
WAL-PATH specifies where to recreate the WAL.

Returns (VALUES transactor block-store) where transactor has replayed
the WAL and is ready for use."
  (with-open-file (in path :direction :input
                      :element-type '(unsigned-byte 8))
    ;; Magic
    (let ((magic (read-uint32 in)))
      (unless (= magic +backup-magic+)
        (error "Invalid backup file: bad magic ~A" magic)))
    ;; Version
    (let ((version (read-uint32 in)))
      (unless (= version +backup-version+)
        (error "Unsupported backup version: ~A" version)))
    ;; Schema
    (let* ((schema-size (read-uint64 in))
           (schema-bytes (make-array schema-size :element-type '(unsigned-byte 8)))
           (_ (read-sequence schema-bytes in))
           (schema (decode-schema-from-backup (conspack:decode schema-bytes))))
      (declare (ignore _))
      ;; WAL
      (let* ((wal-size (read-uint64 in))
             (wal-bytes (make-array wal-size :element-type '(unsigned-byte 8)))
             (_ (read-sequence wal-bytes in)))
        (declare (ignore _))
        (when wal-path
          (with-open-file (out wal-path :direction :output
                               :element-type '(unsigned-byte 8)
                               :if-exists :supersede
                               :if-does-not-exist :create)
            (write-sequence wal-bytes out)))
        ;; Blocks
        (let* ((block-count (read-uint64 in))
               (store (when block-store-dir
                        (kairos/storage/block:make-file-block-store block-store-dir))))
          (dotimes (i block-count)
            (let* ((hex-len (read-uint32 in))
                   (hex-bytes (make-array hex-len :element-type '(unsigned-byte 8)))
                   (_ (read-sequence hex-bytes in))
                   (hex (babel:octets-to-string hex-bytes :encoding :ascii))
                   (data-len (read-uint64 in))
                   (data (make-array data-len :element-type '(unsigned-byte 8)))
                   (_ (read-sequence data in)))
              (declare (ignore _))
              (when store
                (kairos/storage/block:block-store-put store data))))
          ;; Create transactor and replay WAL
          (let ((wal (when wal-path (kairos/storage/wal:make-wal wal-path)))
                (tx (kairos/transactor:make-transactor :schema schema)))
            (when wal
              (setf (slot-value tx 'kairos/transactor::wal) wal)
              (kairos/transactor:replay-wal tx))
            (values tx store)))))))

;; ── Schema encoding for backup ──

(defun encode-schema-for-backup (schema)
  "Encode SCHEMA as a plist suitable for cl-conspack encoding."
  (let ((attrs (hash-table-alist (kairos/schema:schema-attributes schema))))
    (list :attributes
          (mapcar (lambda (kv)
                    (let ((attr (cdr kv)))
                      (list :name (kairos/schema:attribute-name attr)
                            :type (kairos/schema:attribute-type attr)
                            :cardinality (kairos/schema:attribute-cardinality attr)
                            :unique (kairos/schema:attribute-unique attr)
                            :indexed (kairos/schema:attribute-indexed attr)
                            :history (kairos/schema:attribute-history attr)
                            :doc (kairos/schema:attribute-doc attr))))
                  attrs))))

(defun decode-schema-from-backup (encoded)
  "Decode a schema from the backup format."
  (let ((attrs (getf encoded :attributes)))
    (apply #'kairos/schema:make-schema
           (mapcar (lambda (a)
                     (make-instance 'kairos/schema:attribute
                                    :name (getf a :name)
                                    :type (getf a :type)
                                    :cardinality (getf a :cardinality)
                                    :unique (getf a :unique)
                                    :indexed (getf a :indexed)
                                    :history (getf a :history)
                                    :doc (getf a :doc)))
                   attrs))))

;; ── Helpers ──

(defun write-uint32 (stream value)
  "Write a 32-bit unsigned integer to STREAM (big-endian)."
  (write-byte (ldb (byte 8 24) value) stream)
  (write-byte (ldb (byte 8 16) value) stream)
  (write-byte (ldb (byte 8  8) value) stream)
  (write-byte (ldb (byte 8  0) value) stream))

(defun read-uint32 (stream)
  "Read a 32-bit unsigned integer from STREAM (big-endian)."
  (logior (ash (read-byte stream) 24)
          (ash (read-byte stream) 16)
          (ash (read-byte stream)  8)
          (ash (read-byte stream)  0)))

(defun write-uint64 (stream value)
  "Write a 64-bit unsigned integer to STREAM (big-endian)."
  (write-byte (ldb (byte 8 56) value) stream)
  (write-byte (ldb (byte 8 48) value) stream)
  (write-byte (ldb (byte 8 40) value) stream)
  (write-byte (ldb (byte 8 32) value) stream)
  (write-byte (ldb (byte 8 24) value) stream)
  (write-byte (ldb (byte 8 16) value) stream)
  (write-byte (ldb (byte 8  8) value) stream)
  (write-byte (ldb (byte 8  0) value) stream))

(defun read-uint64 (stream)
  "Read a 64-bit unsigned integer from STREAM (big-endian)."
  (logior (ash (read-byte stream) 56)
          (ash (read-byte stream) 48)
          (ash (read-byte stream) 40)
          (ash (read-byte stream) 32)
          (ash (read-byte stream) 24)
          (ash (read-byte stream) 16)
          (ash (read-byte stream)  8)
          (ash (read-byte stream)  0)))

(defun read-file-bytes (path)
  "Read an entire file into a byte vector."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let* ((size (file-length in))
           (buf (make-array size :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun hash-table-alist (ht)
  "Convert a hash table to an alist."
  (let (result)
    (maphash (lambda (k v) (push (cons k v) result)) ht)
    result))
