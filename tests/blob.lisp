;;;; tests/blob.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Tests for binary large object (blob) storage.

(in-package #:kairos/tests/blob)

(def-suite :kairos/blob
  :description "Blob storage tests."
  :in :kairos)

(in-suite :kairos/blob)

(defun make-octets (contents)
  "Create an octet vector from a list of byte values."
  (make-array (length contents)
              :element-type '(unsigned-byte 8)
              :initial-contents contents))

(test store-and-retrieve-blob
  "Storing a blob and retrieving it returns the same data."
  (let* ((store (kairos/storage/block:make-memory-block-store))
         (data (make-octets '(72 73 33 0 255 128 1 2 3)))
         (ref (kairos/blob:store-blob store data :mime-type "application/octet-stream")))
    (is-true (kairos/blob:blob-ref-block-id ref))
    (is (= 9 (kairos/blob:blob-ref-size ref)))
    (is (string= "application/octet-stream" (kairos/blob:blob-ref-mime-type ref)))
    (is (stringp (kairos/blob:blob-ref-hex ref)))
    (let ((retrieved (kairos/blob:retrieve-blob store ref)))
      (is-true retrieved)
      (is (equalp data retrieved)))))

(test blob-idempotent
  "Storing the same data twice returns the same block-id."
  (let* ((store (kairos/storage/block:make-memory-block-store))
         (data (make-octets '(1 2 3 4 5)))
         (ref1 (kairos/blob:store-blob store data))
         (ref2 (kairos/blob:store-blob store data)))
    (is (kairos/storage/block:block-id= (kairos/blob:blob-ref-block-id ref1)
                                        (kairos/blob:blob-ref-block-id ref2)))
    (is (string= (kairos/blob:blob-ref-hex ref1)
                 (kairos/blob:blob-ref-hex ref2)))))

(test blob-verified-retrieval
  "Verified retrieval returns correct data for a valid blob."
  (let* ((store (kairos/storage/block:make-memory-block-store))
         (data (make-octets '(10 20 30 40 50 60 70 80)))
         (ref (kairos/blob:store-blob store data)))
    (let ((retrieved (kairos/blob:retrieve-blob-verified store ref)))
      (is (equalp data retrieved)))))

(test blob-from-hex
  "A blob-ref can be reconstructed from a hex string."
  (let* ((store (kairos/storage/block:make-memory-block-store))
         (data (make-octets '(255 254 253 252)))
         (ref (kairos/blob:store-blob store data :mime-type "image/png"))
         (hex (kairos/blob:blob-ref-hex ref)))
    ;; Reconstruct from hex (as would be stored in the database)
    (let ((ref2 (kairos/blob:blob-ref-from-hex hex :size 4 :mime-type "image/png")))
      (is (string= hex (kairos/blob:blob-ref-hex ref2)))
      (is (= 4 (kairos/blob:blob-ref-size ref2)))
      (is (string= "image/png" (kairos/blob:blob-ref-mime-type ref2)))
      ;; Can retrieve using the reconstructed ref
      (let ((retrieved (kairos/blob:retrieve-blob store ref2)))
        (is (equalp data retrieved))))))

(test blob-exists-p
  "blob-exists-p returns T for stored blobs, NIL for missing ones."
  (let* ((store (kairos/storage/block:make-memory-block-store))
         (data (make-octets '(1 2 3)))
         (ref (kairos/blob:store-blob store data))
         (fake-ref (kairos/blob:blob-ref-from-hex
                    (make-string 64 :initial-element #\0))))
    (is-true (kairos/blob:blob-exists-p store ref))
    (is-false (kairos/blob:blob-exists-p store fake-ref))))

(test delete-blob
  "Deleting a blob removes it from the store."
  (let* ((store (kairos/storage/block:make-memory-block-store))
         (data (make-octets '(9 8 7 6)))
         (ref (kairos/blob:store-blob store data)))
    (is-true (kairos/blob:blob-exists-p store ref))
    (is-true (kairos/blob:delete-blob store ref))
    (is-false (kairos/blob:blob-exists-p store ref))
    (is-false (kairos/blob:delete-blob store ref))))

(test store-blob-and-transact
  "store-blob-and-transact stores the blob and transacts a datom."
  (let* ((store (kairos/storage/block:make-memory-block-store))
         (schema (kairos/schema:make-schema
                  (kairos/blob:make-blob-attribute :file/content-hash
                                                   :doc "File content hash")))
         (tx (kairos/transactor:make-transactor :schema schema))
         (data (make-octets '(100 101 102 103 104))))
    (kairos/schema:register-attribute schema
      (kairos/blob:make-blob-attribute :file/content-hash
                                       :doc "File content hash"))
    (let ((ref (kairos/blob:store-blob-and-transact
                tx store data
                :entity-id 1 :attribute :file/content-hash
                :mime-type "image/jpeg")))
      (is-true ref)
      (is (string= "image/jpeg" (kairos/blob:blob-ref-mime-type ref)))
      ;; Verify the datom was transacted
      (let ((db (kairos/transactor:transactor-db tx)))
        (let ((entity (kairos/transactor:view-lookup-entity db 1)))
          (is-true entity)
          (is-true (find-if (lambda (d)
                              (and (eq (kairos/datom:datom-a d) :file/content-hash)
                                   (stringp (kairos/datom:datom-v d))
                                   (string= (kairos/blob:blob-ref-hex ref)
                                            (kairos/datom:datom-v d))))
                            entity)))))))

(test retrieve-blob-via-peer
  "Retrieving a blob through a peer uses the cache."
  (let* ((store (kairos/storage/block:make-memory-block-store))
         (data (make-octets '(1 2 3 4 5 6 7 8 9 10)))
         (ref (kairos/blob:store-blob store data))
         (peer (kairos/peer:make-peer :storage store)))
    ;; First retrieval: cache miss
    (let ((retrieved (kairos/blob:retrieve-blob-via-peer peer ref)))
      (is (equalp data retrieved)))
    ;; Second retrieval: cache hit
    (let ((retrieved (kairos/blob:retrieve-blob-via-peer peer ref)))
      (is (equalp data retrieved)))
    ;; Check cache stats
    (multiple-value-bind (hits misses)
        (kairos/peer:peer-cache-stats peer)
      (is (= 1 hits))
      (is (= 1 misses)))))

(test blob-attribute-creation
  "make-blob-attribute creates a valid attribute for blob references."
  (let ((attr (kairos/blob:make-blob-attribute :file/content
                                               :cardinality kairos/schema:+card-one+
                                               :indexed t
                                               :doc "File content hash")))
    (is (eq :file/content (kairos/schema:attribute-name attr)))
    (is (eq kairos/schema:+type-string+ (kairos/schema:attribute-type attr)))
    (is (eq kairos/schema:+card-one+ (kairos/schema:attribute-cardinality attr)))
    (is (string= "File content hash" (kairos/schema:attribute-doc attr)))))
