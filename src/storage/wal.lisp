;;;; src/storage/wal.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Write-ahead log for transaction durability.

(in-package #:kairos/storage/wal)

(defclass wal ()
  ((path     :initarg :path :reader wal-path
             :documentation "Filesystem path of the WAL file.")
   (owner    :accessor wal-owner :initform nil)
   (checkpoint-floor :accessor wal-checkpoint-floor :initform 0)
   (stream   :accessor wal-stream :initform nil
             :documentation "File stream for appending records.")
   (incomplete :accessor wal-incomplete-p :initform nil
               :documentation "A partial final frame makes this log read-only.")
   (position :accessor wal-position :initform 0
             :documentation "Byte offset of the next record to write.")
   (next-id  :accessor wal-next-id :initform 1
             :documentation "Next transaction id to assign.")
   (encryption-key :initarg :encryption-key :reader wal-encryption-key
                   :initform nil
                   :documentation "Optional KAIROS/CRYPTO:ENCRYPTION-KEY for
encryption at rest.  When non-NIL, each WAL record is encrypted with
AES-256-CTR + HMAC-SHA256 before being written to disk, and decrypted
after being read.  When NIL, records are stored in plaintext (for
backwards compatibility and testing)."))
  (:documentation
   "Write-ahead log for transaction durability.

The WAL is the durability primitive of the transactor.  Every
transaction is appended to the WAL and fsync'd before being published
to readers, so that a crash at any point leaves a recoverable log of
all committed transactions.

On startup, the transactor reads the WAL from the beginning, replays
each transaction into the indexes, and then begins appending new
transactions at the end.

When an encryption key is provided, records are encrypted at rest
using AES-256-CTR + HMAC-SHA256 (authenticated encryption). New
frames carry a checked length and a protected schema fingerprint.
Legacy length-prefixed frames remain readable."))

(defstruct (tx-record
  (:copier nil)
  (:predicate tx-record-p))
  "A single transaction record in the WAL.
ID is a monotonically increasing transaction id.  DATOMS is a vector of
datoms asserted or retracted in this transaction.  TIMESTAMP is Unix
milliseconds at which the transaction was committed."
  (id 0 :type (unsigned-byte 64))
  (schema-id nil)
  (datoms (vector) :type vector)
  (timestamp 0 :type (unsigned-byte 64)))

(defun sync-parent-directory (path)
  "Persist creation or replacement of PATH, not just its file contents."
  (let ((fd (sb-posix:open (namestring (uiop:pathname-directory-pathname (truename path)))
                           (logior sb-posix:o-directory sb-posix:o-rdonly) 0)))
    (unwind-protect (sb-posix:fsync fd) (sb-posix:close fd))))

(define-condition writer-busy (error)
  ((path :initarg :path :reader busy-path))
  (:report (lambda (c out) (format out "Writer lock unavailable for ~A." (busy-path c)))))

(sb-alien:define-alien-routine ("flock" %flock) sb-alien:int
  (fd sb-alien:int) (operation sb-alien:int))

(defun acquire-writer (path)
  "Hold a stable inode across WAL replacements. Never unlink the lock file."
  (let* ((lock (make-pathname :defaults path :type "kairos-lock"))
         (fd (sb-posix:open (namestring lock)
                            (logior sb-posix:o-creat sb-posix:o-rdwr sb-posix:o-nofollow)
                            #o600))
         (owned nil))
    (unwind-protect
         (progn
           (sb-posix:fcntl fd sb-posix:f-setfd 1) ; FD_CLOEXEC
           ;; BSD flock LOCK_EX | LOCK_NB. Separate opens in one image conflict too.
           (unless (zerop (%flock fd 6)) (error 'writer-busy :path path))
           (setf owned t)
           fd)
      (unless owned (sb-posix:close fd)))))

(defun reopen-stream (wal)
  (let ((stream (open (wal-path wal) :direction :output :if-exists :append
                      :if-does-not-exist :create :element-type '(unsigned-byte 8))))
    (setf (wal-stream wal) stream (wal-position wal) (file-length stream))))

(defun make-wal (path &key encryption-key)
  "Create or open a WAL at PATH.
If the file exists, existing records are read to determine the next
transaction id and position; otherwise a new file is created.

If ENCRYPTION-KEY (a KAIROS/CRYPTO:ENCRYPTION-KEY) is provided,
records are encrypted at rest.  The key must be the same one used
when the WAL was originally created; otherwise records cannot be
decrypted and WAL-READ will signal DECRYPTION-FAILED."
  (let* ((path (or (probe-file path) (merge-pathnames path)))
         (wal (make-instance 'wal :path path :encryption-key encryption-key))
         (ready nil))
    (when (member (pathname-type path) '("ckpt" "kairos-lock") :test #'equal)
      (error "Reserved database extension: ~A" path))
    (setf (wal-owner wal) (acquire-writer path))
    (unwind-protect
         (let ((existing (probe-file path)))
           (when existing
             (when (> (sb-posix:stat-nlink (sb-posix:stat (namestring path))) 1)
               (error "WAL must not have multiple hard links."))
             (multiple-value-bind (records incomplete offset floor) (wal-read-raw wal)
               (declare (ignore offset))
               (setf (wal-incomplete-p wal) incomplete
                     (wal-checkpoint-floor wal) floor
                     (wal-next-id wal) (1+ (if records (tx-record-id (car (last records))) floor)))))
           (reopen-stream wal)
           (unless existing (sync-parent-directory path))
           (setf ready t)
           wal)
      (unless ready (wal-close wal)))))

(defvar *durability-hook* nil "Test-only observation of persistence boundaries.")

(defun boundary (point)
  (when *durability-hook* (funcall *durability-hook* point)))

(defconstant +frame-magic+ #x4b574c32)
(defconstant +rotation-magic+ #x4b524f32)

(defun protect-bytes (bytes key)
  (if key (encrypt bytes key)
      (concatenate-octets (ironclad:digest-sequence :sha256 bytes) bytes)))

(defun verify-bytes (bytes key)
  (if key (decrypt bytes key)
      (let ((payload (subseq bytes 32)))
        (unless (equalp (subseq bytes 0 32) (ironclad:digest-sequence :sha256 payload))
          (error "Storage checksum mismatch."))
        payload)))

(defun write-rotation-header (out cutoff key)
  "A rotated log with no records must not look like a brand new database."
  (let ((bytes (protect-bytes (uint64-to-octets cutoff) key)))
    (write-sequence (uint32-to-octets +rotation-magic+) out)
    (write-byte (length bytes) out)
    (write-sequence bytes out)))

(defun read-rotation-header (stream)
  (let ((buf (make-array 4 :element-type '(unsigned-byte 8))))
    (when (zerop (file-position stream))
      (if (and (= (read-sequence buf stream) 4) (= (read-uint32 buf 0) +rotation-magic+))
          (let ((bytes (make-array (read-byte stream) :element-type '(unsigned-byte 8))))
            (unless (= (length bytes) (read-sequence bytes stream))
              (error "Truncated WAL rotation header."))
            bytes)
          (progn (file-position stream 0) nil)))))

(defun write-frame (out record key)
  (let* ((id (or (tx-record-schema-id record)
                 (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
         (data (protect-bytes (concatenate-octets id (encode-tx-record record)) key))
         (size (length data)))
    (check-type size (unsigned-byte 32))
    (boundary :before-append)
    (write-sequence (uint32-to-octets +frame-magic+) out)
    (write-sequence (uint32-to-octets size) out)
    (write-sequence (uint32-to-octets (logxor size #xffffffff)) out)
    (when *durability-hook* (finish-output out) (boundary :frame-header))
    (write-sequence data out)
    (+ 12 size)))

(defun check-record-schema (record fingerprint)
  (when (and (tx-record-schema-id record)
             (not (equalp fingerprint (tx-record-schema-id record))))
    (error "Schema differs from WAL transaction ~D." (tx-record-id record))))

(defun wal-append (wal datoms &key (sync-p t) schema-id)
  "Append a transaction (containing DATOMS) to WAL and return a
TX-RECORD with the assigned transaction id.

By default the record is fsync'd before returning: durability per
transaction. With SYNC-P NIL the bytes are written and flushed to the
OS but not fsync'd; the caller becomes responsible for calling
WAL-SYNC before treating the transaction as durable. Group commit
uses this to make N concurrent transactions pay a single fsync."
  (when (wal-incomplete-p wal)
    (error "Incomplete last WAL record at ~A. Recover the valid prefix before appending."
           (wal-path wal)))
  (let* ((id (wal-next-id wal))
         (timestamp (get-universal-time-ms))
         (record (make-tx-record :id id
                                 :datoms (coerce datoms 'vector)
                                 :schema-id schema-id :timestamp timestamp))
         (stream (or (wal-stream wal) (error "WAL is closed."))))
    (incf (wal-position wal) (write-frame stream record (wal-encryption-key wal)))
    (finish-output stream)
    (boundary :after-append)
    (when sync-p (wal-sync wal))
    (incf (wal-next-id wal))
    record))

(defun wal-read (wal)
  "Read all TX-RECORDs from WAL, from the beginning.
Returns a list of complete TX-RECORDs in log order and a second value
indicating an incomplete final frame. This is not a publication barrier."
  (wal-read-raw wal))

(defun wal-read-from (wal position)
  "Read TX-RECORDs from WAL starting at byte offset POSITION.
Used for peer catch-up and incremental recovery."
  (with-open-file (stream (wal-path wal) :element-type '(unsigned-byte 8))
    (file-position stream position)
    (read-records-from-stream stream (wal-encryption-key wal))))

(defun wal-read-raw (wal)
  "Read all records from the WAL file (used internally)."
  (with-open-file (stream (wal-path wal) :element-type '(unsigned-byte 8))
    (read-records-from-stream stream (wal-encryption-key wal))))

(defun read-frame (stream end key)
  (let ((header (make-array 4 :element-type '(unsigned-byte 8))))
    (flet ((word ()
             (unless (= 4 (read-sequence header stream)) (return-from read-frame nil))
             (read-uint32 header 0)))
      (let* ((first (word))
             (modern (= first +frame-magic+))
             (size (if modern (word) first)))
        (when (and modern (/= (word) (logxor size #xffffffff)))
          (error "Invalid WAL frame length."))
        (when (> size (- end (file-position stream))) (return-from read-frame nil))
        (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
          (unless (= size (read-sequence bytes stream)) (error "WAL changed during recovery."))
          (if modern
              (let* ((body (verify-bytes bytes key))
                     (id (subseq body 0 32))
                     (record (decode-tx-record (subseq body 32))))
                (unless (every #'zerop id) (setf (tx-record-schema-id record) id))
                record)
              (decode-tx-record (if key (decrypt bytes key) bytes))))))))

(defun read-records-from-stream (stream &optional encryption-key)
  "Return the complete prefix and a second value indicating a torn tail.
Do not mistake decoding, decryption or I/O errors for clean end of file."
  (loop with end = (file-length stream)
        with records = nil
        with header = (read-rotation-header stream)
        with floor = (if header (read-uint64 (verify-bytes header encryption-key) 0) 0)
        for offset = (file-position stream)
        while (< offset end)
        do (let ((record (read-frame stream end encryption-key)))
             (unless record (return (values (nreverse records) t offset floor)))
             (when (and (or records header)
                        (/= (tx-record-id record)
                            (1+ (if records (tx-record-id (first records)) floor))))
               (error "Nonconsecutive WAL transaction ~D." (tx-record-id record)))
             (push record records))
        finally (return (values (nreverse records) nil end floor))))

(defun copy-wal-prefix (path destination &key encryption-key)
  "Copy verified complete frames from a torn WAL to a NEW file.
Never modify the original. Keep the corresponding checkpoint with the copy."
  (let* ((source (truename path)) (fd (acquire-writer source)))
    (unwind-protect
         (with-open-file (in source :element-type '(unsigned-byte 8))
           (multiple-value-bind (records incomplete offset)
               (read-records-from-stream in encryption-key)
             (unless incomplete (error "No torn WAL tail found."))
             (file-position in 0)
             (with-open-file (out destination :direction :output :if-exists :error
                                              :element-type '(unsigned-byte 8))
               (loop with buf = (make-array 65536 :element-type '(unsigned-byte 8))
                     for left = offset then (- left n)
                     for n = (min left (length buf))
                     while (plusp left)
                     do (unless (= (read-sequence buf in :end n) n) (error "Short WAL read."))
                        (write-sequence buf out :end n))
               (finish-output out)
               (sb-posix:fsync (sb-sys:fd-stream-fd out)))
             (sync-parent-directory destination)
             (values (length records) offset)))
      (sb-posix:close fd))))

(defgeneric wal-sync (wal)
  (:documentation "Force pending WAL writes to disk (fsync)."))

(defmethod wal-sync ((wal wal))
  (let ((stream (wal-stream wal)))
    (finish-output stream)
    (boundary :before-sync)
    (sb-posix:fsync (sb-sys:fd-stream-fd stream))
    (boundary :after-sync)))

(defun wal-close (wal)
  "Close the WAL file.  Subsequent appends will signal an error."
  (unwind-protect
       (when (wal-stream wal) (close (wal-stream wal)))
    (setf (wal-stream wal) nil)
    (when (wal-owner wal)
      (sb-posix:close (wal-owner wal))
      (setf (wal-owner wal) nil))))

;; ── TX record encoding ──

(defun encode-tx-record (record)
  "Encode a TX-RECORD into an octet vector.
Format:
  [8 bytes: id (uint64)]
  [8 bytes: timestamp (uint64)]
  [4 bytes: datom count (uint32)]
  [variable: concatenated datom encodings]"
  (let ((parts '())
        (datoms (tx-record-datoms record))
        (count (length (tx-record-datoms record))))
    (push (uint64-to-octets (tx-record-id record)) parts)
    (push (uint64-to-octets (tx-record-timestamp record)) parts)
    (push (uint32-to-octets count) parts)
    (dotimes (i count)
      (push (kairos/datom:encode-datom (aref datoms i)) parts))
    (apply #'concatenate-octets (nreverse parts))))

(defun decode-tx-record (octets)
  "Decode an octet vector (from ENCODE-TX-RECORD) into a TX-RECORD."
  (let ((offset 0)
        (id 0) (timestamp 0))
    (multiple-value-bind (v new-offset) (read-uint64 octets offset)
      (setf id v offset new-offset))
    (multiple-value-bind (v new-offset) (read-uint64 octets offset)
      (setf timestamp v offset new-offset))
    (multiple-value-bind (count new-offset) (read-uint32 octets offset)
      (setf offset new-offset)
      (when (> count (floor (- (length octets) offset) 22))
        (error "Invalid WAL datom count."))
      (let ((datoms (make-array count :fill-pointer 0 :adjustable t)))
        (dotimes (i count)
          (multiple-value-bind (datom new-offset)
              (kairos/datom:decode-datom octets offset)
            (setf offset new-offset)
            (vector-push-extend datom datoms)))
        (unless (= offset (length octets)) (error "Trailing bytes in WAL record ~D." id))
        (make-tx-record :id id :timestamp timestamp :datoms datoms)))))

;; ── Binary helpers ──

(defun uint32-to-octets (value)
  "Encode VALUE as 4 big-endian bytes."
  (make-array 4 :element-type '(unsigned-byte 8)
              :initial-contents (list (ldb (byte 8 24) value)
                                      (ldb (byte 8 16) value)
                                      (ldb (byte 8  8) value)
                                      (ldb (byte 8  0) value))))

(defun uint64-to-octets (value)
  "Encode VALUE as 8 big-endian bytes."
  (make-array 8 :element-type '(unsigned-byte 8)
              :initial-contents (list (ldb (byte 8 56) value)
                                      (ldb (byte 8 48) value)
                                      (ldb (byte 8 40) value)
                                      (ldb (byte 8 32) value)
                                      (ldb (byte 8 24) value)
                                      (ldb (byte 8 16) value)
                                      (ldb (byte 8  8) value)
                                      (ldb (byte 8  0) value))))

(defun read-uint32 (buffer offset)
  "Read 4 big-endian bytes.  Returns (VALUES value new-offset)."
  (values (logior (ash (aref buffer (+ offset 0)) 24)
                  (ash (aref buffer (+ offset 1)) 16)
                  (ash (aref buffer (+ offset 2))  8)
                  (ash (aref buffer (+ offset 3))  0))
          (+ offset 4)))

(defun read-uint64 (buffer offset)
  "Read 8 big-endian bytes.  Returns (VALUES value new-offset)."
  (values (logior (ash (aref buffer (+ offset 0)) 56)
                  (ash (aref buffer (+ offset 1)) 48)
                  (ash (aref buffer (+ offset 2)) 40)
                  (ash (aref buffer (+ offset 3)) 32)
                  (ash (aref buffer (+ offset 4)) 24)
                  (ash (aref buffer (+ offset 5)) 16)
                  (ash (aref buffer (+ offset 6))  8)
                  (ash (aref buffer (+ offset 7))  0))
          (+ offset 8)))

(defun concatenate-octets (&rest vectors)
  "Concatenate multiple octet vectors into one."
  (let ((total (reduce #'+ vectors :key #'length)))
    (let ((result (make-array total :element-type '(unsigned-byte 8)))
          (offset 0))
      (dolist (v vectors result)
        (replace result v :start1 offset)
        (incf offset (length v))))))

(defun get-universal-time-ms ()
  "Return current time as milliseconds since Unix epoch."
  (let ((now (get-universal-time)))
    ;; get-universal-time is seconds since 1900-01-01
    ;; Unix epoch is 1970-01-01 = 2208988800 seconds later
    (* (- now 2208988800) 1000)))

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'wal-position 'function)
      "Return the byte offset of the next record to write in WAL.")

(setf (documentation 'tx-record-id 'function)
      "Return the transaction id of a TX-RECORD.")

(setf (documentation 'tx-record-timestamp 'function)
      "Return the Unix timestamp (milliseconds) of a TX-RECORD.")

(setf (documentation 'tx-record-datoms 'function)
      "Return the list of datoms in a TX-RECORD.")

(setf (documentation 'wal-path 'function)
      "Return the filesystem path of WAL's backing file.")
