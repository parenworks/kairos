;;;; src/checkpoint.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; WAL compaction via checkpointing.
;;;;
;;;; A checkpoint serializes the current database basis (all datoms from
;;;; all four indexes plus the schema) to a file.  After a checkpoint,
;;;; WAL records with tx-id <= the checkpoint's tx-id can be truncated.
;;;;
;;;; On startup, the transactor loads the latest checkpoint (if any) and
;;;; then replays only WAL records with tx-id > checkpoint-tx-id.

(in-package #:kairos/checkpoint)

;; ── Constants ──

(defconstant +checkpoint-magic+ #x4B435054  ; "KCPT"
  "Magic number identifying a Kairos checkpoint file.")

(defconstant +checkpoint-version+ 1
  "Checkpoint format version.")

(defparameter *default-checkpoint-suffix* ".ckpt"
  "Suffix appended to the WAL path to derive the checkpoint path.")

(defparameter *default-max-wal-size* (* 64 1024 1024)
  "Default maximum WAL size in bytes before automatic checkpoint+truncate.
64 MB by default.")

;; ── Path helpers ──

(defun checkpoint-path (wal-path)
  "Derive the checkpoint file path from the WAL path.
The checkpoint file sits next to the WAL with a .ckpt suffix."
  (check-type wal-path (or string pathname))
  (make-pathname :defaults wal-path
                 :type "ckpt"))

(defun checkpoint-exists-p (wal-path)
  "Return T if a checkpoint file exists for the WAL at WAL-PATH."
  (probe-file (checkpoint-path wal-path)))

;; ── Checkpoint structure ──

(defstruct (checkpoint
  (:copier nil)
  (:predicate checkpoint-p))
  "A loaded checkpoint: the basis at a specific tx-id.
TX-ID is the transaction id at which the checkpoint was taken.
DATOMS is a vector of all datoms in the basis (from all indexes).
SCHEMA is the schema at the checkpoint point."
  (tx-id 0 :type (unsigned-byte 64))
  (datoms (vector) :type vector)
  (schema nil))

;; ── Create checkpoint ──

(defun create-checkpoint (transactor &key path)
  "Create a checkpoint of TRANSACTOR's current basis.
Writes all datoms from the EAVT index (which contains all datoms) plus
the schema to a checkpoint file.  Returns the checkpoint's tx-id.

PATH overrides the default checkpoint path (derived from the WAL path).
If the transactor has no WAL, PATH must be supplied."
  (bt:with-lock-held ((kairos/transactor::transactor-lock transactor))
    (write-current-checkpoint transactor path)))

(defun write-current-checkpoint (transactor path)
  (when (kairos/transactor::transactor-write-failure transactor)
    (error "Reopen the database before checkpointing an uncertain WAL."))
  (let* ((full-db (kairos/transactor:transactor-full-db transactor))
         (tx-id (kairos/transactor:basis-tx-id full-db))
         (schema (kairos/transactor:basis-schema full-db))
         (wal (kairos/transactor:transactor-wal transactor))
         (ckpt-path (or path (and wal (checkpoint-path (kairos/storage/wal:wal-path wal))))))
    (unless ckpt-path
      (error "Cannot create checkpoint: transactor has no WAL and no PATH supplied."))
    (when (and wal (kairos/storage/wal::wal-incomplete-p wal))
      (error "Recover the incomplete WAL before checkpointing."))
    (when (and wal (equal (truename (kairos/storage/wal:wal-path wal)) (probe-file ckpt-path)))
      (error "Checkpoint and WAL must be different files."))
    ;; Get all datoms from the EAVT index (contains all datoms)
    (let ((all-datoms (kairos/index/eavt:eavt-range
                       (kairos/transactor:basis-index full-db :eavt)
                       0 (1- (ash 1 64)))))
      (write-checkpoint-file ckpt-path tx-id schema all-datoms)
      tx-id)))

(defmacro with-durable-replacement ((out path) &body body)
  "Sync a sibling file before atomically replacing the old one. Sync
the directory before permitting a dependent operation such as rotation."
  (let ((tmp (gensym "TEMP")) (target (gensym "TARGET")))
    `(let ((,target (merge-pathnames ,path)))
       (ensure-directories-exist ,target)
       (uiop:with-temporary-file
           (:pathname ,tmp :stream ,out :direction :output :keep t
            :directory (uiop:pathname-directory-pathname ,target)
            :element-type '(unsigned-byte 8))
         ,@body
         (finish-output ,out)
         (sb-posix:fsync (sb-sys:fd-stream-fd ,out))
         :close-stream
         (sb-posix:rename (namestring ,tmp) (namestring ,target))
         (kairos/storage/wal::sync-parent-directory ,target)))))

(defun write-checkpoint-file (path tx-id schema datoms)
  "Write a checkpoint file to PATH.
Format:
  [4-byte magic: KCPT]
  [4-byte version: 1]
  [8-byte tx-id]
  [8-byte schema-size] [schema bytes (cl-conspack)]
  [8-byte datom-count]
  [for each datom: encode-datom]"
  (with-durable-replacement (out path)
    ;; Magic
    (write-uint32 out +checkpoint-magic+)
    ;; Version
    (write-uint32 out +checkpoint-version+)
    ;; TX-ID
    (write-uint64 out tx-id)
    ;; Schema (cl-conspack encoded, same format as backup)
    (let ((schema-bytes (conspack:encode (encode-schema-for-checkpoint schema))))
      (write-uint64 out (length schema-bytes))
      (write-sequence schema-bytes out))
    ;; Datoms
    (let ((count (length datoms)))
      (write-uint64 out count)
      (dolist (d datoms)
        (let ((encoded (kairos/datom:encode-datom d)))
          (write-uint32 out (length encoded))
          (write-sequence encoded out)))))
  (values))

;; ── Load checkpoint ──

(defun checkpoint-bytes (in count)
  (when (> count (- (file-length in) (file-position in)))
    (error "Incomplete checkpoint field."))
  (let ((bytes (make-array count :element-type '(unsigned-byte 8))))
    (unless (= count (read-sequence bytes in)) (error "Truncated checkpoint."))
    bytes))

(defun load-checkpoint (path)
  "Load a checkpoint from PATH.
Returns NIL for an absent checkpoint. Invalid or truncated files signal an error."
  (when (probe-file path)
    (with-open-file (in path :element-type '(unsigned-byte 8))
      ;; Magic
      (let ((magic (read-uint32 in)))
        (unless (= magic +checkpoint-magic+)
          (error "Invalid checkpoint file: bad magic ~A" magic)))
      ;; Version
      (let ((version (read-uint32 in)))
        (unless (= version +checkpoint-version+)
          (error "Unsupported checkpoint version: ~A" version)))
      ;; TX-ID
      (let ((tx-id (read-uint64 in)))
        ;; Schema
        (let* ((schema-size (read-uint64 in))
               (schema-bytes (checkpoint-bytes in schema-size))
               (schema (decode-schema-from-checkpoint
                        (conspack:decode schema-bytes))))
          ;; Datoms
          (let* ((count (read-uint64 in))
                 (datoms (make-array (min count 1024) :fill-pointer 0 :adjustable t)))
            (dotimes (i count)
              (let* ((dlen (read-uint32 in))
                     (dbuf (checkpoint-bytes in dlen)))
                (vector-push-extend (kairos/datom:decode-datom dbuf) datoms)))
            (unless (= (file-position in) (file-length in))
              (error "Unexpected trailing checkpoint data."))
            (make-checkpoint :tx-id tx-id :datoms datoms :schema schema)))))))

;; ── WAL truncation ──

(defun truncate-wal (wal checkpoint-tx-id)
  "Truncate WAL records with tx-id <= CHECKPOINT-TX-ID.
Rewrites the WAL file keeping only records with tx-id > CHECKPOINT-TX-ID.
The caller must serialize this operation with writes."
  (when (kairos/storage/wal::wal-incomplete-p wal)
    (error "Refusing to rotate a WAL with a partial record."))
  (let ((path (kairos/storage/wal:wal-path wal))
        (original-next-id (kairos/storage/wal::wal-next-id wal)))
    (when (probe-file path)
      ;; Read all records
      (let ((all-records (kairos/storage/wal:wal-read wal)))
        ;; Keep only records after the checkpoint
        (let ((kept (remove-if (lambda (r)
                                 (<= (kairos/storage/wal:tx-record-id r) checkpoint-tx-id))
                               all-records)))
          ;; Close the WAL if open
          (kairos/storage/wal:wal-close wal)
          ;; Rewrite the file with only kept records
          (with-durable-replacement (out path)
            (dolist (record kept)
              (let* ((encoded (kairos/storage/wal::encode-tx-record record))
                     (payload (if (kairos/storage/wal:wal-encryption-key wal)
                                  (kairos/crypto:encrypt encoded (kairos/storage/wal:wal-encryption-key wal))
                                  encoded)))
                (write-uint32 out (length payload))
                (write-sequence payload out))))
          ;; Reopen for append
          (let ((new-wal (kairos/storage/wal:make-wal path
                                                       :encryption-key (kairos/storage/wal:wal-encryption-key wal))))
            ;; Copy state back to the original wal object, but preserve
            ;; the original next-id so new transactions get the correct tx-id
            ;; (not 1 when the WAL was fully truncated).
            (setf (kairos/storage/wal::wal-stream wal) (kairos/storage/wal::wal-stream new-wal)
                  (kairos/storage/wal::wal-position wal) (kairos/storage/wal::wal-position new-wal)
                  (kairos/storage/wal::wal-next-id wal) (max original-next-id
                                                              (kairos/storage/wal::wal-next-id new-wal)))
            ;; Close the new wal's stream so we don't have two handles
            (setf (kairos/storage/wal::wal-stream new-wal) nil)
            (values (length kept) (length all-records))))))))

;; ── Checkpoint + truncate ──

(defun checkpoint-and-truncate (transactor &key path)
  "Create a checkpoint and truncate the WAL in one operation.
If PATH is supplied, also save the checkpoint at the standard recovery path.
Returns (VALUES checkpoint-tx-id records-kept records-removed)."
  (bt:with-lock-held ((kairos/transactor::transactor-lock transactor))
    (let* ((wal (kairos/transactor:transactor-wal transactor))
           (tx-id (write-current-checkpoint transactor path)))
      (if wal
          (progn
            ;; Recovery only looks at the standard path. Never rotate
            ;; against a checkpoint that CONNECT cannot discover.
            (when (and path (not (equal (truename path)
                                        (probe-file (checkpoint-path (kairos/storage/wal:wal-path wal))))))
              (write-current-checkpoint transactor nil))
            (multiple-value-bind (kept total)
                (truncate-wal wal tx-id)
              (values tx-id kept (- total kept))))
          (values tx-id 0 0)))))

;; ── Recovery from checkpoint ──

(defun recover-from-checkpoint (wal-path &key encryption-key schema)
  "Recover a basis from a checkpoint (if any) and WAL replay.
Returns (VALUES basis wal) where basis is the recovered database basis
and wal is an open WAL ready for appending.

If a checkpoint exists at (checkpoint-path WAL-PATH), the basis is
loaded from it and only WAL records with tx-id > checkpoint-tx-id are
replayed.  If no checkpoint exists, all WAL records are replayed from
scratch.

SCHEMA (if provided) overrides the checkpoint's schema; otherwise the
checkpoint's schema is used (or an empty schema if no checkpoint)."
  (let* ((ckpt-path (checkpoint-path wal-path))
         (ckpt (when (checkpoint-exists-p wal-path)
                 (load-checkpoint ckpt-path)))
         (cutoff (if ckpt (checkpoint-tx-id ckpt) 0))
         (base (if ckpt
                   (build-basis-from-datoms (checkpoint-datoms ckpt)
                                            (or schema (checkpoint-schema ckpt)) cutoff)
                   (kairos/transactor:make-basis :schema schema)))
         (wal (kairos/storage/wal:make-wal wal-path :encryption-key encryption-key))
         (ready nil))
    (unwind-protect
         (progn
           (dolist (record (kairos/storage/wal:wal-read wal))
             (let ((id (kairos/storage/wal:tx-record-id record)))
               (when (> id cutoff)
                 (unless (= id (1+ (kairos/transactor:basis-tx-id base)))
                   (error "Missing checkpoint or transaction before WAL record ~D." id))
                 (setf base (kairos/transactor:apply-transaction
                             base (kairos/storage/wal:tx-record-datoms record) id)))))
           ;; A completely rotated WAL has no record from which to infer this.
           (setf (kairos/storage/wal::wal-next-id wal)
                 (1+ (kairos/transactor:basis-tx-id base))
                 ready t)
           (values base wal))
      (unless ready (kairos/storage/wal:wal-close wal)))))

(defun build-basis-from-datoms (datoms schema tx-id)
  "Build a BASIS from a vector of datoms, schema, and tx-id.
Uses bulk-insert to insert all datoms into all four indexes at once."
  (let ((datom-list (coerce datoms 'list))
        (eavt (kairos/index/eavt:make-eavt-index))
        (aevt (kairos/index/aevt:make-aevt-index))
        (avet (kairos/index/avet:make-avet-index))
        (vaet (kairos/index/vaet:make-vaet-index)))
    (setf eavt (kairos/index/eavt:eavt-bulk-insert eavt datom-list)
          aevt (kairos/index/aevt:aevt-bulk-insert aevt datom-list)
          avet (kairos/index/avet:avet-bulk-insert avet datom-list)
          vaet (kairos/index/vaet:vaet-bulk-insert vaet datom-list))
    (let* ((indexes (list :eavt eavt :aevt aevt :avet avet :vaet vaet))
           (base (kairos/transactor:make-basis :tx-id tx-id :indexes indexes :schema schema))
           (stats (kairos/transactor:fold-into-stats (make-hash-table :test 'eq) datoms)))
      ;; EAVT order is not chronological. Count active assertions but keep
      ;; historical extrema so as-of scans cannot exclude retracted values.
      (loop for entry being the hash-values of stats do (setf (getf entry :count) 0))
      (dolist (d (kairos/transactor:view-scan-datoms (kairos/transactor:make-basis-view base)))
        (incf (getf (gethash (kairos/datom:datom-a d) stats) :count)))
      (kairos/transactor:make-basis
       :tx-id tx-id :indexes indexes :schema schema :stats stats
       :fulltext (kairos/transactor:fold-into-fulltext (make-hash-table :test 'eq) datoms)))))

;; ── Transactor creation with checkpoint recovery ──

(defun make-transactor-with-checkpoint (wal-path &key encryption-key schema)
  "Create a transactor that recovers from a checkpoint (if any) before
replaying the WAL.  This is the recommended way to create a transactor
for a database that may have been checkpointed.

If a checkpoint exists at (checkpoint-path WAL-PATH), the basis is
loaded from it and only WAL records with tx-id > checkpoint-tx-id are
replayed.  If no checkpoint exists, all WAL records are replayed from
scratch (same as MAKE-TRANSACTOR).

SCHEMA (if provided) overrides the checkpoint's schema."
  (multiple-value-bind (basis wal)
      (recover-from-checkpoint wal-path :encryption-key encryption-key
                                        :schema schema)
    (let ((tx (kairos/transactor:make-transactor
               :wal nil
               :schema (kairos/transactor:basis-schema basis))))
      ;; Install the recovered basis and WAL
      (setf (kairos/transactor:transactor-full-db tx) basis
            (slot-value tx 'kairos/transactor::wal) wal
            (slot-value tx 'kairos/transactor::db)
            (kairos/transactor:make-basis-view basis))
      (kairos/transactor::reserve-entity-ids
       tx (kairos/transactor:view-scan-datoms (kairos/transactor:db-history basis)))
      tx)))

;; ── WAL rotation ──

(defun wal-size (wal)
  "Return the current WAL file size in bytes."
  (with-open-file (f (kairos/storage/wal:wal-path wal) :element-type '(unsigned-byte 8))
    (file-length f)))

(defun maybe-rotate-wal (transactor &key (max-size *default-max-wal-size*))
  "Check if the WAL exceeds MAX-SIZE bytes; if so, checkpoint and truncate.
Returns T if rotation occurred, NIL otherwise."
  (let ((wal (kairos/transactor:transactor-wal transactor)))
    (when (and wal (probe-file (kairos/storage/wal:wal-path wal)))
      (let ((size (wal-size wal)))
        (when (> size max-size)
          (checkpoint-and-truncate transactor)
          t)))))

;; ── Schema encoding (same format as backup) ──

(defun encode-schema-for-checkpoint (schema)
  "Encode SCHEMA as a plist suitable for cl-conspack encoding.
Same format as backup's encode-schema-for-backup."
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

(defun decode-schema-from-checkpoint (encoded)
  "Decode a schema from the checkpoint format."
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

;; ── Binary helpers ──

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

(defun hash-table-alist (ht)
  "Convert a hash table to an alist."
  (let (result)
    (maphash (lambda (k v) (push (cons k v) result)) ht)
    result))
