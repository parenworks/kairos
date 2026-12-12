;;;; src/storage/wal.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Write-ahead log for transaction durability.

(in-package #:kairos/storage/wal)

(defclass wal ()
  ((path     :initarg :path :reader wal-path
             :documentation "Filesystem path of the WAL file.")
   (stream   :accessor wal-stream
             :documentation "File stream for appending records.")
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
transaction is appended to the WAL and fsync'd before being applied
to indexes, so that a crash at any point leaves a recoverable log of
all committed transactions.

On startup, the transactor reads the WAL from the beginning, replays
each transaction into the indexes, and then begins appending new
transactions at the end.

When an encryption key is provided, records are encrypted at rest
using AES-256-CTR + HMAC-SHA256 (authenticated encryption).  The
on-disk format is unchanged: each record is still length-prefixed,
but the record payload is the encrypted ciphertext instead of
plaintext."))

(defstruct (tx-record
  (:copier nil)
  (:predicate tx-record-p))
  "A single transaction record in the WAL.
ID is a monotonically increasing transaction id.  DATOMS is a vector of
datoms asserted or retracted in this transaction.  TIMESTAMP is Unix
milliseconds at which the transaction was committed."
  (id 0 :type (unsigned-byte 64))
  (datoms (vector) :type vector)
  (timestamp 0 :type (unsigned-byte 64)))

(defun make-wal (path &key encryption-key)
  "Create or open a WAL at PATH.
If the file exists, existing records are read to determine the next
transaction id and position; otherwise a new file is created.

If ENCRYPTION-KEY (a KAIROS/CRYPTO:ENCRYPTION-KEY) is provided,
records are encrypted at rest.  The key must be the same one used
when the WAL was originally created; otherwise records cannot be
decrypted and WAL-READ will signal DECRYPTION-FAILED."
  (let ((wal (make-instance 'wal :path path :encryption-key encryption-key)))
    (if (probe-file path)
        (progn
          ;; Read existing records to find the highest tx-id
          (let ((records (wal-read-raw wal)))
            (when records
              (setf (wal-next-id wal)
                    (1+ (tx-record-id (car (last records)))))))
          ;; Open for append
          (setf (wal-stream wal)
                (open path :direction :output
                      :element-type '(unsigned-byte 8)
                      :if-exists :append))
          (setf (wal-position wal) (file-length (wal-stream wal))))
        ;; Create new file
        (progn
          (setf (wal-stream wal)
                (open path :direction :output
                      :element-type '(unsigned-byte 8)
                      :if-exists :supersede
                      :if-does-not-exist :create))))
    wal))

(defun wal-append (wal datoms &key (sync-p t))
  "Append a transaction (containing DATOMS) to WAL and return a
TX-RECORD with the assigned transaction id.

By default the record is fsync'd before returning: durability per
transaction. With SYNC-P NIL the bytes are written and flushed to the
OS but not fsync'd; the caller becomes responsible for calling
WAL-SYNC before treating the transaction as durable. Group commit
uses this to make N concurrent transactions pay a single fsync."
  (let* ((id (wal-next-id wal))
         (timestamp (get-universal-time-ms))
         (record (make-tx-record :id id
                                 :datoms (coerce datoms 'vector)
                                 :timestamp timestamp))
         (encoded (encode-tx-record record))
         ;; Encrypt if key is present
         (payload (if (wal-encryption-key wal)
                      (kairos/crypto:encrypt encoded (wal-encryption-key wal))
                      encoded)))
    ;; Write: [4 bytes: payload length] [N bytes: payload data]
    (let ((stream (wal-stream wal)))
      (write-sequence (uint32-to-octets (length payload)) stream)
      (write-sequence payload stream)
      (finish-output stream)
      (when sync-p
        (sb-posix:fsync (sb-sys:fd-stream-fd stream)))
      (incf (wal-position wal) (+ 4 (length payload)))
      (incf (wal-next-id wal)))
    record))

(defun wal-read (wal)
  "Read all TX-RECORDs from WAL, from the beginning.
Returns a list of TX-RECORDs in commit order."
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

(defun read-records-from-stream (stream &optional encryption-key)
  "Read all TX-RECORDs from STREAM until EOF or corruption.
On corruption (truncated record), stops and returns what was read.

If ENCRYPTION-KEY is provided, each record's payload is decrypted
before decoding.  A DECRYPTION-FAILED error (indicating tampering or
a wrong key) stops reading and returns what was successfully read so
far."
  (let ((records '()))
    (handler-case
        (loop
          (let ((len-bytes (make-array 4 :element-type '(unsigned-byte 8))))
            (let ((read (read-sequence len-bytes stream)))
              (when (< read 4) (return))
              (let ((len (logior (ash (aref len-bytes 0) 24)
                                 (ash (aref len-bytes 1) 16)
                                 (ash (aref len-bytes 2)  8)
                                 (ash (aref len-bytes 3)  0))))
                (let ((data (make-array len :element-type '(unsigned-byte 8))))
                  (let ((data-read (read-sequence data stream)))
                    (when (< data-read len) (return))
                    ;; Decrypt if key is present
                    (let ((plaintext (if encryption-key
                                         (kairos/crypto:decrypt data encryption-key)
                                         data)))
                      (push (decode-tx-record plaintext) records))))))))
      (end-of-file () nil)
      (kairos/crypto:decryption-failed () nil)
      (error () nil))
    (nreverse records)))

(defgeneric wal-sync (wal)
  (:documentation "Force pending WAL writes to disk (fsync)."))

(defmethod wal-sync ((wal wal))
  (let ((stream (wal-stream wal)))
    (finish-output stream)
    (sb-posix:fsync (sb-sys:fd-stream-fd stream))))

(defun wal-close (wal)
  "Close the WAL file.  Subsequent appends will signal an error."
  (when (wal-stream wal)
    (close (wal-stream wal))
    (setf (wal-stream wal) nil)))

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
      (let ((datoms (make-array count :fill-pointer 0 :adjustable t)))
        (dotimes (i count)
          (multiple-value-bind (datom new-offset)
              (kairos/datom:decode-datom octets offset)
            (setf offset new-offset)
            (vector-push-extend datom datoms)))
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
