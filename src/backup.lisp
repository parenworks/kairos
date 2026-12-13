;;;; src/backup.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Backup and restore utilities for Kairos databases.
;;;;
;;;; V2 shares the checked snapshot format with checkpoints and includes
;;;; the committed history rather than a potentially rotated WAL suffix.
;;;; Legacy v1 archives remain readable:
;;;;   [4-byte magic: "KDB1"]
;;;;   [4-byte version: 1]
;;;;   [8-byte schema-size] [schema bytes (cl-conspack)]
;;;;   [8-byte wal-size] [WAL bytes (raw file content)]
;;;;   [8-byte block-count] [for each block:
;;;;     [4-byte id-length] [id-hex-string]
;;;;     [8-byte data-length] [data bytes]]

(in-package #:kairos/backup)

(defconstant +backup-magic+ #x4B444231  ; "KDB1"
  "Magic number identifying a Kairos backup file.")

(defconstant +backup-version+ 3
  "Backup format version.")

;; ── Backup ──

(defun backup-to-file (transactor path &key block-store encryption-key)
  "Save the complete published basis, optionally including verified blocks.
Use ENCRYPTION-KEY or inherit the WAL key. Return the number of bytes written."
  (bt:with-lock-held ((kairos/transactor::transactor-lock transactor))
    (let* ((wal (kairos/transactor:transactor-wal transactor))
           (base (kairos/transactor:transactor-full-db transactor))
           (key (or encryption-key (and wal (kairos/storage/wal:wal-encryption-key wal)))))
      (when (or (kairos/transactor::transactor-write-failure transactor)
                (and wal (kairos/storage/wal:wal-incomplete-p wal)))
        (error "Reopen the database before backing up an uncertain WAL."))
      (when (and (typep block-store 'kairos/storage/block:encrypted-block-store) (not key))
        (error "Supply a backup key for encrypted blocks."))
      (when (and wal (probe-file path)
                 (or (equal (truename path) (truename (kairos/storage/wal:wal-path wal)))
                     (equal (truename path)
                            (probe-file (kairos/checkpoint:checkpoint-path
                                         (kairos/storage/wal:wal-path wal))))))
        (error "Backup destination must not replace the WAL or checkpoint."))
      (kairos/checkpoint::write-snapshot
       path +backup-magic+ (kairos/transactor:basis-tx-id base)
       (kairos/transactor:basis-schema base)
       (kairos/transactor:view-scan-datoms (kairos/transactor:db-history base))
       key (kairos/transactor::basis-times base)
       (when block-store
         (loop for id in (kairos/storage/block:block-store-list block-store)
               collect (list (kairos/storage/block:block-id-string id)
                             (or (kairos/storage/block:block-store-get-verified block-store id)
                                 (error "Missing backup block.")))))))))

;; ── Restore ──

(defun read-legacy-backup (in key)
  (flet ((field () (kairos/checkpoint::checkpoint-bytes in (read-uint64 in))))
    (let* ((schema (kairos/checkpoint::decode-schema-from-checkpoint (conspack:decode (field))))
           (base (kairos/transactor:make-basis :schema schema))
           (log (field))
           (blocks (loop repeat (read-uint64 in)
                         collect (list (babel:octets-to-string
                                        (kairos/checkpoint::checkpoint-bytes in (read-uint32 in))
                                        :encoding :ascii)
                                       (field)))))
      (unless (= (file-position in) (file-length in)) (error "Trailing backup data."))
      (uiop:with-temporary-file (:stream data :direction :io :element-type '(unsigned-byte 8))
        (write-sequence log data)
        (file-position data 0)
        (multiple-value-bind (records torn) (kairos/storage/wal::read-records-from-stream data key)
          (when torn (error "Incomplete WAL in legacy backup."))
          (loop for record in records for expected from 1 do
            (unless (= expected (kairos/storage/wal:tx-record-id record))
              (error "Missing WAL prefix in legacy backup."))
            (setf base (kairos/transactor:apply-transaction
                        base (kairos/storage/wal:tx-record-datoms record) expected
                        (kairos/storage/wal:tx-record-timestamp record))))))
      (values base blocks))))

(defun read-backup (path key)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (unless (= (read-uint32 in) +backup-magic+) (error "Invalid backup magic."))
    (let ((version (read-uint32 in)))
      (ecase version
        (1 (read-legacy-backup in key))
        ((2 3)
         (multiple-value-bind (snapshot blocks)
             (kairos/checkpoint::read-snapshot in +backup-magic+ key version)
           (values (kairos/checkpoint:build-basis-from-datoms
                    (kairos/checkpoint:checkpoint-datoms snapshot)
                    (kairos/checkpoint:checkpoint-schema snapshot)
                    (kairos/checkpoint:checkpoint-tx-id snapshot)
                    :times (kairos/checkpoint::checkpoint-times snapshot))
                   blocks)))))))

(defun restore-from-file (path &key block-store-dir wal-path encryption-key)
  "Verify PATH first. Restore in memory or to an empty WAL-PATH.
Return a ready transactor and the restored block store."
  (multiple-value-bind (base blocks) (read-backup path encryption-key)
    (loop for (hex bytes) in blocks do
      (unless (equal hex (kairos/storage/block:block-id-string
                          (kairos/storage/block:make-block-id bytes)))
        (error "Backup block checksum mismatch.")))
    (when wal-path (ensure-directories-exist wal-path))
    (let ((wal (and wal-path (kairos/storage/wal:make-wal wal-path :encryption-key encryption-key)))
          (ready nil))
      (unwind-protect
           (progn
             (when (and wal (or (plusp (kairos/storage/wal:wal-position wal))
                                (kairos/checkpoint:checkpoint-exists-p (kairos/storage/wal:wal-path wal))))
               (error "Restore requires a fresh database destination."))
             (let* ((tx (kairos/checkpoint::transactor-from-basis base wal))
                    (backend (cond (block-store-dir
                                    (kairos/storage/block:make-file-block-store block-store-dir))
                                   (blocks (kairos/storage/block:make-memory-block-store))))
                    (store (if (and encryption-key backend)
                               (kairos/storage/block:make-encrypted-block-store backend encryption-key)
                               backend)))
               (dolist (block blocks) (kairos/storage/block:block-store-put store (second block)))
               (when wal (kairos/checkpoint:checkpoint-and-truncate tx))
               (setf ready t)
               (values tx store)))
        (when (and wal (not ready)) (kairos/storage/wal:wal-close wal))))))

(defun read-uint32 (stream)
  "Read a 32-bit unsigned integer from STREAM (big-endian)."
  (logior (ash (read-byte stream) 24)
          (ash (read-byte stream) 16)
          (ash (read-byte stream)  8)
          (ash (read-byte stream)  0)))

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
