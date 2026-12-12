;;;; src/storage/block.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Content-addressed block store.

(in-package #:kairos/storage/block)

(defclass block-store ()
  ()
  (:documentation
   "Abstract base class for content-addressed block stores.

A block store maps BLOCK-ID (a SHA-256 hash of content) to an opaque
octet vector.  Blocks are immutable: once written, their content never
changes.  This immutability is the foundation of Kairos's time-travel
semantics.

Subclasses implement BLOCK-STORE-GET, BLOCK-STORE-PUT,
BLOCK-STORE-EXISTS-P, and BLOCK-STORE-LIST for a specific backend
(local files, S3, DynamoDB, in-memory)."))

(defstruct (block-id
  (:copier nil)
  (:predicate block-id-p)
  (:constructor make-block-id% (hash)))
  "Content address of a block: a SHA-256 digest as an octet vector."
  (hash (make-array 32 :element-type '(unsigned-byte 8))
   :type (vector (unsigned-byte 8) 32)))

(defun make-block-id (data)
  "Compute the BLOCK-ID for DATA (an octet vector) by SHA-256 hashing it.
Returns a BLOCK-ID struct whose HASH slot is the 32-byte digest."
  (let ((digest (ironclad:digest-sequence :sha256 data)))
    (make-block-id% digest)))

(defun block-id-string (block-id)
  "Return the hex string representation of BLOCK-ID's hash."
  (ironclad:byte-array-to-hex-string (block-id-hash block-id)))

(defun block-id= (id1 id2)
  "Return T if ID1 and ID2 refer to the same block (same hash)."
  (equalp (block-id-hash id1) (block-id-hash id2)))

(defun verify-block (block-id data)
  "Return T if DATA's SHA-256 hash matches BLOCK-ID.
This is the integrity check for content-addressed blocks: re-hash the
data on read and compare to the expected block-id.  A mismatch
indicates silent corruption (bit rot, disk error, truncated write)."
  (equalp (block-id-hash block-id)
          (ironclad:digest-sequence :sha256 data)))

(define-condition block-corruption (error)
  ((block-id :reader block-corruption-id :initarg :block-id)
   (expected-hash :reader block-corruption-expected :initarg :expected-hash)
   (actual-hash :reader block-corruption-actual :initarg :actual-hash))
  (:documentation
   "Signaled when a block's content does not match its content address.
This indicates silent corruption: the data on disk has been altered
since it was written (bit rot, disk error, truncated write, etc.).")
  (:report
   (lambda (condition stream)
     (format stream "Block corruption detected: ~A
  expected hash: ~A
  actual hash:   ~A"
             (block-corruption-id condition)
             (ironclad:byte-array-to-hex-string
              (block-corruption-expected condition))
             (ironclad:byte-array-to-hex-string
              (block-corruption-actual condition))))))

(defun block-store-get-verified (store block-id)
  "Return the octet vector at BLOCK-ID, verifying its integrity.
Signals BLOCK-CORRUPTION if the stored data's hash does not match
BLOCK-ID.  Returns NIL if the block is not found."
  (let ((data (block-store-get store block-id)))
    (when data
      (let ((actual-hash (ironclad:digest-sequence :sha256 data)))
        (unless (equalp (block-id-hash block-id) actual-hash)
          (error 'block-corruption
                 :block-id block-id
                 :expected-hash (block-id-hash block-id)
                 :actual-hash actual-hash))))
    data))

(defgeneric block-store-get (store block-id)
  (:documentation
   "Return the octet vector stored at BLOCK-ID in STORE, or NIL if
not found.  Signals BLOCK-NOT-FOUND if the block should exist but
doesn't (e.g. corrupt index reference)."))

(defgeneric block-store-put (store data)
  (:documentation
   "Store DATA (an octet vector) in STORE and return its BLOCK-ID.
If a block with the same hash already exists, the existing block is
returned unchanged - PUT is idempotent."))

(defgeneric block-store-put-with-id (store block-id data)
  (:documentation
   "Store DATA in STORE under the given BLOCK-ID.
This is used by ENCRYPTED-BLOCK-STORE to store ciphertext under a
plaintext-derived block-id.  The default implementation computes
the block-id from DATA and stores it, ignoring BLOCK-ID - subclasses
that need to support external block-ids should override this.")
  (:method ((store block-store) block-id data)
    (block-store-put store data)))

(defgeneric block-store-exists-p (store block-id)
  (:documentation
   "Return T if STORE contains a block with the given BLOCK-ID."))

(defgeneric block-store-delete (store block-id)
  (:documentation
   "Remove the block at BLOCK-ID from STORE.
WARNING: deleting blocks that are still referenced by indexes will
corrupt the database.  This operation is intended for garbage
collection of unreachable blocks only."))

(defgeneric block-store-list (store &optional prefix)
  (:documentation
   "Return a list of all BLOCK-IDs in STORE, optionally filtered by
PREFIX (a hex string that block IDs must start with)."))

;; ── Memory block store ──

(defclass memory-block-store (block-store)
  ((table :reader memory-block-store-table
          :initform (make-hash-table :test 'equalp :synchronized t)))
  (:documentation
   "A block store that keeps blocks in an in-memory hash table.
Suitable for testing and ephemeral databases.  Contents are lost when
the Lisp image exits."))

(defun make-memory-block-store ()
  "Create a new empty MEMORY-BLOCK-STORE."
  (make-instance 'memory-block-store))

(defmethod block-store-get ((store memory-block-store) block-id)
  (gethash (block-id-hash block-id) (memory-block-store-table store)))

(defmethod block-store-put ((store memory-block-store) data)
  (let ((id (make-block-id data)))
    (setf (gethash (block-id-hash id) (memory-block-store-table store))
          data)
    id))

(defmethod block-store-put-with-id ((store memory-block-store) block-id data)
  (setf (gethash (block-id-hash block-id) (memory-block-store-table store))
        data)
  block-id)

(defmethod block-store-exists-p ((store memory-block-store) block-id)
  (nth-value 1 (gethash (block-id-hash block-id)
                        (memory-block-store-table store))))

(defmethod block-store-delete ((store memory-block-store) block-id)
  (remhash (block-id-hash block-id) (memory-block-store-table store)))

(defmethod block-store-list ((store memory-block-store) &optional prefix)
  (let ((results '()))
    (maphash (lambda (hash _)
               (declare (ignore _))
               (let ((id (make-block-id% hash)))
                 (when (or (null prefix)
                           (starts-with-p (block-id-string id) prefix))
                   (push id results))))
             (memory-block-store-table store))
    (nreverse results)))

(defun starts-with-p (string prefix)
  "Return T if STRING starts with PREFIX."
  (and (>= (length string) (length prefix))
       (string= string prefix :end1 (length prefix))))

;; ── File block store ──

(defclass file-block-store (block-store)
  ((directory :initarg :directory :reader file-block-store-directory
              :documentation "Filesystem directory where blocks are stored."))
  (:documentation
   "A block store that persists blocks to a directory on disk.

Each block is stored as a single file named by its hex hash, in a
two-level sharding scheme (first two hex chars as subdirectory) to
avoid directory bloat.  Suitable for local development and
single-peer deployments."))

(defun make-file-block-store (directory)
  "Create a FILE-BLOCK-STORE rooted at DIRECTORY.
The directory and its shard subdirectories are created if they do not
exist."
  (ensure-directories-exist directory)
  (make-instance 'file-block-store :directory directory))

(defun block-file-path (store block-id)
  "Return the filesystem path for BLOCK-ID in STORE.
Uses two-level sharding: first two hex chars as subdirectory, rest as
filename."
  (let* ((hex (block-id-string block-id))
         (shard (subseq hex 0 2))
         (rest (subseq hex 2)))
    (merge-pathnames (make-pathname :directory (list :relative shard)
                                    :name rest)
                     (file-block-store-directory store))))

(defun ensure-shard-dir (store shard)
  "Ensure the shard subdirectory exists in STORE."
  (ensure-directories-exist
   (merge-pathnames (make-pathname :directory (list :relative shard))
                    (file-block-store-directory store))))

(defmethod block-store-get ((store file-block-store) block-id)
  (let ((path (block-file-path store block-id)))
    (when (probe-file path)
      (with-open-file (stream path :element-type '(unsigned-byte 8))
        (let ((buffer (make-array (file-length stream)
                                  :element-type '(unsigned-byte 8))))
          (read-sequence buffer stream)
          buffer)))))

(defmethod block-store-put ((store file-block-store) data)
  (let ((id (make-block-id data))
        (hex (block-id-string (make-block-id data))))
    (ensure-shard-dir store (subseq hex 0 2))
    (let ((path (block-file-path store id)))
      (unless (probe-file path)
        (with-open-file (stream path :direction :output
                                :element-type '(unsigned-byte 8)
                                :if-exists :supersede
                                :if-does-not-exist :create)
          (write-sequence data stream))))
    id))

(defmethod block-store-put-with-id ((store file-block-store) block-id data)
  (let ((hex (block-id-string block-id)))
    (ensure-shard-dir store (subseq hex 0 2))
    (let ((path (block-file-path store block-id)))
      (unless (probe-file path)
        (with-open-file (stream path :direction :output
                                :element-type '(unsigned-byte 8)
                                :if-exists :supersede
                                :if-does-not-exist :create)
          (write-sequence data stream))))
    block-id))

(defmethod block-store-exists-p ((store file-block-store) block-id)
  (probe-file (block-file-path store block-id)))

(defmethod block-store-delete ((store file-block-store) block-id)
  (let ((path (block-file-path store block-id)))
    (when (probe-file path)
      (delete-file path))))

(defmethod block-store-list ((store file-block-store) &optional prefix)
  (let ((results '())
        (dir (file-block-store-directory store)))
    (when (probe-file dir)
      (cl-fad:walk-directory
       dir
       (lambda (path)
         (let* ((shard-dir (first (last (pathname-directory path))))
                 (fname (pathname-name path))
                 (hex (concatenate 'string shard-dir fname))
                 (id (make-block-id% (ironclad:hex-string-to-byte-array hex))))
           (when (or (null prefix)
                     (starts-with-p hex prefix))
             (push id results))))))
    (nreverse results)))

(defun pathname-directory-pathname (path)
  "Return the pathname of the directory containing PATH."
  (make-pathname :directory (pathname-directory path)))

;; ── Encrypted block store ──

(defclass encrypted-block-store (block-store)
  ((backend :initarg :backend :reader encrypted-block-store-backend
            :documentation "The underlying BLOCK-STORE that stores
encrypted blocks.")
   (key :initarg :encryption-key :reader encrypted-block-store-key
        :documentation "KAIROS/CRYPTO:ENCRYPTION-KEY for encrypting
and decrypting block data."))
  (:documentation
   "A block store wrapper that encrypts data at rest.

Wraps any underlying BLOCK-STORE (memory, file, etc.) and transparently
encrypts block data before writing and decrypts after reading.  The
content hash (BLOCK-ID) is computed on the *plaintext* data, so
deduplication and integrity verification work the same as without
encryption.  Only the stored bytes are encrypted.

Encryption: AES-256-CTR + HMAC-SHA256 (authenticated encryption via
KAIROS/CRYPTO:ENCRYPT/DECRYPT).  Each block gets its own nonce, so
identical plaintext blocks produce different ciphertexts (but the same
block-id, since the hash is on plaintext)."))

(defun make-encrypted-block-store (backend encryption-key)
  "Create an ENCRYPTED-BLOCK-STORE wrapping BACKEND with ENCRYPTION-KEY.
The underlying BACKEND stores encrypted bytes; the content hash is
computed on plaintext before encryption."
  (make-instance 'encrypted-block-store :backend backend
                                       :encryption-key encryption-key))

(defmethod block-store-get ((store encrypted-block-store) block-id)
  (let ((ciphertext (block-store-get (encrypted-block-store-backend store)
                                      block-id)))
    (when ciphertext
      (kairos/crypto:decrypt ciphertext (encrypted-block-store-key store)))))

(defmethod block-store-put ((store encrypted-block-store) data)
  ;; Hash the plaintext to get the block-id
  (let ((id (make-block-id data))
        (ciphertext (kairos/crypto:encrypt data
                                            (encrypted-block-store-key store))))
    ;; Store the ciphertext under the plaintext-derived id
    (block-store-put-with-id (encrypted-block-store-backend store) id ciphertext)
    id))

(defmethod block-store-exists-p ((store encrypted-block-store) block-id)
  (block-store-exists-p (encrypted-block-store-backend store) block-id))

(defmethod block-store-delete ((store encrypted-block-store) block-id)
  (block-store-delete (encrypted-block-store-backend store) block-id))

(defmethod block-store-list ((store encrypted-block-store) &optional prefix)
  (block-store-list (encrypted-block-store-backend store) prefix))

(defparameter *default-block-size* 65536
  "Target size in bytes for a single block.  Segments are chunked into
blocks of approximately this size before storage.")

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'block-id-hash 'function)
      "Return the SHA-256 digest (32-byte octet vector) of a BLOCK-ID.")
