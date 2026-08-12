;;;; src/blob.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Binary large object (blob) storage via content-addressed blocks.
;;;;
;;;; Kairos supports binary data natively via :db.type/bytes, but
;;;; storing large blobs (images, audio, video) as datom values would
;;;; load them into all four in-memory indexes.  Instead, this module
;;;; provides a content-addressed blob storage pattern:
;;;;
;;;;   1. Store the binary blob in the block store (returns a block-id)
;;;;   2. Store the block-id hex string as a datom value
;;;;   3. Retrieve the blob on demand via the block store or peer cache
;;;;
;;;; This is the same pattern used by Datomic and Crux: the database
;;;; stores metadata and references, the block store holds the bytes.

(in-package #:kairos/blob)

(defstruct blob-ref
  "A reference to a binary blob stored in a block store.
SLOTS:
  block-id  - The BLOCK-ID (SHA-256 content address) of the blob.
  size      - Size of the blob in bytes.
  mime-type - MIME type of the blob (e.g., \"image/png\"), or NIL.
  hex       - Hex string representation of the block-id hash."
  (block-id nil :read-only t)
  (size 0 :type integer :read-only t)
  (mime-type nil :type (or string null) :read-only t)
  (hex nil :type string :read-only t))

(defun store-blob (block-store data &key mime-type)
  "Store binary DATA (an octet vector) in BLOCK-STORE and return a BLOB-REF.
MIME-TYPE is an optional content type string (e.g., \"image/png\").

The data is content-addressed via SHA-256 and stored as a block.  The
returned BLOB-REF contains the block-id, size, mime-type, and hex
string.  Store the hex string as a datom value to reference the blob
from the database."
  (declare (type (vector (unsigned-byte 8)) data))
  (let ((block-id (kairos/storage/block:block-store-put block-store data)))
    (make-blob-ref
     :block-id block-id
     :size (length data)
     :mime-type mime-type
     :hex (kairos/storage/block:block-id-string block-id))))

(defun retrieve-blob (block-store blob-ref)
  "Retrieve the binary data for BLOB-REF from BLOCK-STORE.
Returns the octet vector, or NIL if the block is not found."
  (kairos/storage/block:block-store-get block-store
                                        (blob-ref-block-id blob-ref)))

(defun retrieve-blob-verified (block-store blob-ref)
  "Retrieve and verify the binary data for BLOB-REF from BLOCK-STORE.
Like RETRIEVE-BLOB, but verifies the block's SHA-256 hash on read.
Signals BLOCK-CORRUPTION if the hash does not match."
  (kairos/storage/block:block-store-get-verified block-store
                                                  (blob-ref-block-id blob-ref)))

(defun retrieve-blob-via-peer (peer blob-ref)
  "Retrieve the binary data for BLOB-REF through PEER's cache.
Uses PEER-FETCH-BLOCK to check the peer's LRU cache first, falling
back to the peer's block store on a cache miss."
  (kairos/peer:peer-fetch-block peer (blob-ref-block-id blob-ref)))

(defun blob-ref-from-hex (hex-string &key size mime-type)
  "Construct a BLOB-REF from a hex string (as stored in the database).
SIZE and MIME-TYPE are optional metadata.  The block-id is reconstructed
from the hex string."
  (let ((hash (ironclad:hex-string-to-byte-array hex-string)))
    (make-blob-ref
     :block-id (kairos/storage/block:make-block-id% hash)
     :size (or size 0)
     :mime-type mime-type
     :hex hex-string)))

(defun blob-exists-p (block-store blob-ref)
  "Return T if the blob referenced by BLOB-REF exists in BLOCK-STORE."
  (kairos/storage/block:block-store-exists-p block-store
                                             (blob-ref-block-id blob-ref)))

(defun delete-blob (block-store blob-ref)
  "Delete the blob referenced by BLOB-REF from BLOCK-STORE.
Returns T if the blob was deleted, NIL if it was not found."
  (kairos/storage/block:block-store-delete block-store
                                           (blob-ref-block-id blob-ref)))

;;; ── Convenience: store blob and transact metadata in one call ──

(defun store-blob-and-transact (transactor block-store data
                                &key entity-id attribute mime-type)
  "Store DATA as a blob and transact a datom referencing it.
Stores the blob in BLOCK-STORE, then transacts a datom on TRANSACTOR
with ENTITY-ID, ATTRIBUTE, and the blob's hex string as the value.
Returns the BLOB-REF."
  (let ((ref (store-blob block-store data :mime-type mime-type)))
    (kairos/transactor:transact
     transactor
     (list (kairos/datom:make-datom entity-id attribute (blob-ref-hex ref))))
    ref))

;;; ── Schema helpers ──

(defconstant +blob-hash-type+ :db.type/string
  "Schema type for blob reference attributes.  Blob hashes are stored
as hex strings, which is the natural representation for datom values.")

(defun make-blob-attribute (name &key cardinality indexed doc)
  "Create an ATTRIBUTE suitable for storing blob references.
NAME is the attribute name (e.g., :file/content-hash).
CARDINALITY defaults to :db.card/one.
INDEXED defaults to T (so you can look up entities by blob hash).
DOC is the attribute documentation string."
  (make-instance 'kairos/schema:attribute
                 :name name
                 :type +blob-hash-type+
                 :cardinality (or cardinality kairos/schema:+card-one+)
                 :unique (when indexed :identity)
                 :doc (or doc "Content-addressed blob reference (hex SHA-256).")))

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'blob-ref-block-id 'function)
      "Return the BLOCK-ID (SHA-256 content address) of BLOB-REF.")

(setf (documentation 'blob-ref-size 'function)
      "Return the size in bytes of the blob referenced by BLOB-REF.")

(setf (documentation 'blob-ref-mime-type 'function)
      "Return the MIME type string of BLOB-REF, or NIL if not set.")

(setf (documentation 'blob-ref-hex 'function)
      "Return the hex string representation of BLOB-REF's block-id hash.")
