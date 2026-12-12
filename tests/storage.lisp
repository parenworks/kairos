;;;; tests/storage.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Unit tests for the storage layer: block store, segment, WAL, B-tree.

(in-package #:kairos/tests/storage)

(def-suite :kairos/storage
  :description "Storage layer tests."
  :in :kairos)

(in-suite :kairos/storage)

;; ── Block store tests ──

(test memory-block-store-put-get
  "PUT then GET returns the same data."
  (let ((store (make-memory-block-store))
        (data (make-array 4 :element-type '(unsigned-byte 8)
                          :initial-contents #(1 2 3 4))))
    (let ((id (block-store-put store data)))
      (is (equalp data (block-store-get store id))))))

(test memory-block-store-idempotent
  "Putting the same data twice returns the same block id."
  (let ((store (make-memory-block-store))
        (data (make-array 3 :element-type '(unsigned-byte 8)
                          :initial-contents #(10 20 30))))
    (let ((id1 (block-store-put store data))
          (id2 (block-store-put store data)))
      (is (block-id= id1 id2)))))

(test memory-block-store-exists
  "EXISTS-P returns T after PUT, NIL before."
  (let ((store (make-memory-block-store))
        (data (make-array 2 :element-type '(unsigned-byte 8)
                          :initial-contents #(5 6))))
    (let ((id (block-store-put store data)))
      (is-true (block-store-exists-p store id))
      (block-store-delete store id)
      (is-false (block-store-exists-p store id)))))

(test memory-block-store-get-missing
  "GET returns NIL for a non-existent block."
  (let ((store (make-memory-block-store)))
    (let ((fake-id (kairos/storage/block::make-block-id% (make-array 32 :element-type '(unsigned-byte 8)))))
      (is-false (block-store-get store fake-id)))))

(test memory-block-store-list
  "LIST returns all block ids."
  (let ((store (make-memory-block-store)))
    (block-store-put store (make-array 1 :element-type '(unsigned-byte 8) :initial-element 1))
    (block-store-put store (make-array 1 :element-type '(unsigned-byte 8) :initial-element 2))
    (is (= 2 (length (block-store-list store))))))

(test block-id-string-is-hex
  "BLOCK-ID-STRING returns a 64-char hex string."
  (let ((id (make-block-id (make-array 4 :element-type '(unsigned-byte 8)
                                          :initial-contents #(0 1 2 3)))))
    (is (= 64 (length (block-id-string id))))))

(test block-id-deterministic
  "Same data produces the same block id."
  (let ((data (make-array 4 :element-type '(unsigned-byte 8)
                          :initial-contents #(42 43 44 45))))
    (is (block-id= (make-block-id data) (make-block-id data)))))

(test file-block-store-put-get
  "File block store persists and retrieves data."
  (let ((dir (merge-pathnames "kairos-test-blocks/" uiop:*temporary-directory*)))
    (uiop:delete-directory-tree dir :if-does-not-exist :ignore :validate t)
    (unwind-protect
         (let ((store (make-file-block-store dir))
               (data (make-array 4 :element-type '(unsigned-byte 8)
                                 :initial-contents #(7 8 9 10))))
           (let ((id (block-store-put store data)))
             (is (equalp data (block-store-get store id)))
             (is-true (block-store-exists-p store id))))
      (uiop:delete-directory-tree dir :if-does-not-exist :ignore :validate t))))

(test verify-block-valid
  "VERIFY-BLOCK returns T for uncorrupted data."
  (let* ((data (make-array 4 :element-type '(unsigned-byte 8)
                           :initial-contents #(1 2 3 4)))
         (id (make-block-id data)))
    (is-true (verify-block id data))))

(test verify-block-corrupted
  "VERIFY-BLOCK returns NIL for corrupted data."
  (let* ((data (make-array 4 :element-type '(unsigned-byte 8)
                           :initial-contents #(1 2 3 4)))
         (id (make-block-id data))
         (corrupted (make-array 4 :element-type '(unsigned-byte 8)
                                :initial-contents #(1 2 3 99))))
    (is-false (verify-block id corrupted))))

(test block-store-get-verified-valid
  "GET-VERIFIED returns data for a valid block."
  (let ((store (make-memory-block-store))
        (data (make-array 4 :element-type '(unsigned-byte 8)
                          :initial-contents #(1 2 3 4))))
    (let ((id (block-store-put store data)))
      (is (equalp data (block-store-get-verified store id))))))

(test block-store-get-verified-corruption
  "GET-VERIFIED signals BLOCK-CORRUPTION for corrupted data."
  (let ((store (make-memory-block-store))
        (data (make-array 4 :element-type '(unsigned-byte 8)
                          :initial-contents #(1 2 3 4))))
    (let ((id (block-store-put store data)))
      ;; Corrupt the stored data in-place
      (setf (gethash (block-id-hash id) (kairos/storage/block::memory-block-store-table store))
            (make-array 4 :element-type '(unsigned-byte 8)
                        :initial-contents #(1 2 3 99)))
      (handler-case
          (progn
            (block-store-get-verified store id)
            (fail "Expected BLOCK-CORRUPTION"))
        (block-corruption ()
          (pass "BLOCK-CORRUPTION signalled correctly"))))))

;; ── Segment tests ──

(test make-segment-sorts-datoms
  "MAKE-SEGMENT sorts datoms by the specified key order."
  (let ((d1 (kairos/datom:make-datom 3 :a "c"))
        (d2 (kairos/datom:make-datom 1 :a "a"))
        (d3 (kairos/datom:make-datom 2 :a "b")))
    (let ((seg (make-segment (list d1 d2 d3) :key-order :eavt)))
      (is (= 3 (segment-count seg)))
      (is (= 1 (kairos/datom:datom-e (aref (segment-datoms seg) 0))))
      (is (= 2 (kairos/datom:datom-e (aref (segment-datoms seg) 1))))
      (is (= 3 (kairos/datom:datom-e (aref (segment-datoms seg) 2)))))))

(test make-segment-empty
  "An empty segment has count 0 and empty datoms."
  (let ((seg (make-segment '() :key-order :eavt)))
    (is (= 0 (segment-count seg)))
    (is-true (segment-empty-p seg))
    (is-false (segment-min-key seg))))

(test segment-encode-decode-roundtrip
  "Segment encode/decode round-trips correctly."
  (let* ((datoms (list (kairos/datom:make-datom 1 :person/name "Alice" 10)
                       (kairos/datom:make-datom 2 :person/name "Bob" 20)
                       (kairos/datom:make-datom 3 :person/age 30 30)))
         (seg (make-segment datoms :key-order :eavt))
         (encoded (segment-encode seg))
         (decoded (segment-decode encoded)))
    (is (= (segment-count seg) (segment-count decoded)))
    (is (eq :eavt (segment-key-order decoded)))
    (dotimes (i (segment-count seg))
      (is (kairos/datom:datom= (aref (segment-datoms seg) i)
                               (aref (segment-datoms decoded) i))))))

(test segment-search-finds-datom
  "SEGMENT-SEARCH finds a datom by its sort key."
  (let* ((datoms (list (kairos/datom:make-datom 1 :a "x")
                       (kairos/datom:make-datom 5 :a "y")
                       (kairos/datom:make-datom 10 :a "z")))
         (seg (make-segment datoms :key-order :eavt)))
    (let ((found (segment-search seg (list 5 (kairos/datom:attr-id-or-self :a) "y" 0))))
      (is-true found)
      (is (= 5 (kairos/datom:datom-e found))))))

(test segment-search-missing-returns-nil
  "SEGMENT-SEARCH returns NIL for a key not in the segment."
  (let ((seg (make-segment (list (kairos/datom:make-datom 1 :a "x"))
                           :key-order :eavt)))
    (is-false (segment-search seg (list 99 (kairos/datom:attr-id-or-self :a) "missing" 0)))))

(test segment-merge-combines
  "SEGMENT-MERGE combines two segments preserving sort order."
  (let* ((seg1 (make-segment (list (kairos/datom:make-datom 1 :a "x")
                                   (kairos/datom:make-datom 3 :a "z"))
                              :key-order :eavt))
         (seg2 (make-segment (list (kairos/datom:make-datom 2 :a "y")
                                   (kairos/datom:make-datom 4 :a "w"))
                              :key-order :eavt))
         (merged (segment-merge seg1 seg2)))
    (is (= 4 (segment-count merged)))
    (is (= 1 (kairos/datom:datom-e (aref (segment-datoms merged) 0))))
    (is (= 2 (kairos/datom:datom-e (aref (segment-datoms merged) 1))))
    (is (= 3 (kairos/datom:datom-e (aref (segment-datoms merged) 2))))
    (is (= 4 (kairos/datom:datom-e (aref (segment-datoms merged) 3))))))

(test segment-split-halves
  "SEGMENT-SPLIT splits a segment at its midpoint."
  (let* ((datoms (loop for i from 1 to 10
                       collect (kairos/datom:make-datom i :a i)))
         (seg (make-segment datoms :key-order :eavt)))
    (multiple-value-bind (left right) (segment-split seg)
      (is (= 5 (segment-count left)))
      (is (= 5 (segment-count right)))
      (is (= 1 (kairos/datom:datom-e (aref (segment-datoms left) 0))))
      (is (= 6 (kairos/datom:datom-e (aref (segment-datoms right) 0)))))))

;; ── WAL tests ──

(test wal-append-and-read
  "WAL append writes records that can be read back."
  (let ((path (merge-pathnames "test-wal.log" uiop:*temporary-directory*)))
    (unwind-protect
         (let ((wal (make-wal path)))
           (wal-append wal (list (kairos/datom:make-datom 1 :a "x")))
           (wal-append wal (list (kairos/datom:make-datom 2 :a "y")))
           (wal-close wal)
           (let* ((wal (make-wal path))
                  (records (wal-read wal)))
             (is (= 2 (length records)))
             (is (= 1 (tx-record-id (first records))))
             (is (= 2 (tx-record-id (second records))))
             (wal-close wal)))
      (delete-file-if-exists path))))

(test wal-assigns-incrementing-ids
  "WAL assigns monotonically increasing transaction ids."
  (let ((path (merge-pathnames "test-wal-ids.log" uiop:*temporary-directory*)))
    (unwind-protect
         (let ((wal (make-wal path)))
           (let ((r1 (wal-append wal (list (kairos/datom:make-datom 1 :a "x"))))
                 (r2 (wal-append wal (list (kairos/datom:make-datom 2 :a "y"))))
                 (r3 (wal-append wal (list (kairos/datom:make-datom 3 :a "z")))))
             (is (= 1 (tx-record-id r1)))
             (is (= 2 (tx-record-id r2)))
             (is (= 3 (tx-record-id r3))))
           (wal-close wal))
      (delete-file-if-exists path))))

(test wal-reopen-continues-ids
  "Reopening a WAL continues from the last transaction id."
  (let ((path (merge-pathnames "test-wal-reopen.log" uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           (let ((wal (make-wal path)))
             (wal-append wal (list (kairos/datom:make-datom 1 :a "x")))
             (wal-append wal (list (kairos/datom:make-datom 2 :a "y")))
             (wal-close wal))
           (let ((wal (make-wal path)))
             (let ((r (wal-append wal (list (kairos/datom:make-datom 3 :a "z")))))
               (is (= 3 (tx-record-id r))))
             (wal-close wal)))
      (delete-file-if-exists path))))

(test wal-read-from-position
  "WAL-READ-FROM reads records starting at a byte offset."
  (let ((path (merge-pathnames "test-wal-pos.log" uiop:*temporary-directory*)))
    (unwind-protect
         (let ((wal (make-wal path)))
           (wal-append wal (list (kairos/datom:make-datom 1 :a "x")))
           (let ((pos (wal-position wal)))
             (wal-append wal (list (kairos/datom:make-datom 2 :a "y")))
             (wal-close wal)
             (let* ((reader (make-wal path))
                    (records (unwind-protect (wal-read-from reader pos) (wal-close reader))))
               (is (= 1 (length records)))
               (is (= 2 (tx-record-id (first records)))))))
      (delete-file-if-exists path))))

(test wal-truncated-record-recovery
  "WAL read stops gracefully at a truncated (partial) final record.
This simulates a crash mid-write: the length prefix was written but
the data payload is incomplete."
  (let ((path (merge-pathnames "test-wal-trunc.log" uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           ;; Write two complete records, then append a partial record
           (let ((wal (make-wal path)))
             (wal-append wal (list (kairos/datom:make-datom 1 :a "x")))
             (wal-append wal (list (kairos/datom:make-datom 2 :a "y")))
             (wal-close wal))
           ;; Append garbage: a length prefix saying 100 bytes but only 3 bytes follow
           (with-open-file (s path :element-type '(unsigned-byte 8)
                                :direction :output
                                :if-exists :append)
             (write-byte 0 s) (write-byte 0 s) (write-byte 0 s) (write-byte 100 s)
             (write-byte 1 s) (write-byte 2 s) (write-byte 3 s))
           ;; Reading should return the two valid records and stop at the partial one
           (let* ((wal (make-wal path))
                  (records (wal-read wal)))
             (is (= 2 (length records)))
             (is (= 1 (tx-record-id (first records))))
             (is (= 2 (tx-record-id (second records))))
             ;; Appending beyond a torn record would make all future writes unreachable.
             (signals error (wal-append wal (list (make-datom 3 :a "lost"))))
             (wal-close wal)))
      (delete-file-if-exists path))))

(test wal-empty-read
  "Reading an empty WAL returns an empty list."
  (let ((path (merge-pathnames "test-wal-empty.log" uiop:*temporary-directory*)))
    (unwind-protect
         (progn
           ;; Create the file but don't write anything
           (with-open-file (s path :element-type '(unsigned-byte 8)
                                :direction :output
                                :if-exists :supersede))
           (let* ((reader (make-wal path))
                  (records (unwind-protect (wal-read reader) (wal-close reader))))
             (is (null records))))
      (delete-file-if-exists path))))

(test s3-transport-contract
  (let ((objects (make-hash-table :test 'equal)))
    (flet ((fake-aws (args)
             (let* ((op (second (member "s3api" args :test #'equal)))
                    (id (second (member "--key" args :test #'equal)))
                    (file (car (last args)))
                    (data (gethash id objects)))
               (cond ((equal op "put-object")
                      (assert (member "--if-none-match" args :test #'equal))
                      (if data (values "" "(PreconditionFailed)" 254)
                          (progn (setf (gethash id objects) (kairos/backup::read-file-bytes file))
                                 (values "" "" 0))))
                     ((equal op "list-objects-v2")
                      (values (format nil "~{~A~^~T~}" (loop for k being the hash-keys of objects collect k))
                              "" 0))
                     ((null data) (values "" "(404)" 254))
                     (t (cond ((equal op "get-object")
                               (with-open-file (out file :direction :output :if-exists :supersede
                                                        :element-type '(unsigned-byte 8))
                                 (write-sequence data out)))
                              ((equal op "delete-object") (remhash id objects)))
                        (values "" "" 0))))))
      (let* ((store (make-s3-block-store "test" :runner #'fake-aws))
             (data (babel:string-to-octets "task history"))
             (id (block-store-put store data)))
        (is (block-id= id (block-store-put store data)))
        (is (block-store-exists-p store id))
        (is (equalp data (block-store-get-verified store id)))
        (is (block-id= id (first (block-store-list store))))
        (block-store-delete store id)
        (is (null (block-store-get store id)))
        (signals error
          (block-store-exists-p (make-s3-block-store "test" :runner
                                  (lambda (args) (declare (ignore args)) (values "" "(403)" 254)))
                                id))))))

(test file-block-store-persists-across-reopen
  "File block store data survives close and reopen."
  (let ((dir (merge-pathnames "kairos-test-blocks-reopen/" uiop:*temporary-directory*)))
    (uiop:delete-directory-tree dir :if-does-not-exist :ignore :validate t)
    (unwind-protect
         (let ((data (make-array 4 :element-type '(unsigned-byte 8)
                                 :initial-contents #(7 8 9 10)))
               id)
           ;; Write
           (let ((store (make-file-block-store dir)))
             (setf id (block-store-put store data)))
           ;; Reopen and read
           (let ((store (make-file-block-store dir)))
             (is-true (block-store-exists-p store id))
             (is (equalp data (block-store-get store id)))))
      (uiop:delete-directory-tree dir :if-does-not-exist :ignore :validate t))))

(test file-block-store-list-after-reopen
  "File block store LIST returns all blocks after reopen."
  (let ((dir (merge-pathnames "kairos-test-blocks-list/" uiop:*temporary-directory*)))
    (uiop:delete-directory-tree dir :if-does-not-exist :ignore :validate t)
    (unwind-protect
         (progn
           (let ((store (make-file-block-store dir)))
             (block-store-put store (make-array 1 :element-type '(unsigned-byte 8) :initial-element 1))
             (block-store-put store (make-array 1 :element-type '(unsigned-byte 8) :initial-element 2))
             (block-store-put store (make-array 1 :element-type '(unsigned-byte 8) :initial-element 3)))
           (let ((store (make-file-block-store dir)))
             (is (= 3 (length (block-store-list store))))))
      (uiop:delete-directory-tree dir :if-does-not-exist :ignore :validate t))))

(test file-block-store-get-missing
  "File block store GET returns NIL for non-existent block."
  (let ((dir (merge-pathnames "kairos-test-blocks-missing/" uiop:*temporary-directory*)))
    (uiop:delete-directory-tree dir :if-does-not-exist :ignore :validate t)
    (unwind-protect
         (let ((store (make-file-block-store dir)))
           (let ((fake-id (kairos/storage/block::make-block-id%
                           (make-array 32 :element-type '(unsigned-byte 8)))))
             (is-false (block-store-get store fake-id))))
      (uiop:delete-directory-tree dir :if-does-not-exist :ignore :validate t))))

(defun delete-file-if-exists (path)
  (when (probe-file path)
    (delete-file path)))

;; ── B-tree tests ──

(test btree-empty
  "A new B-tree is empty."
  (let ((tree (make-btree :key-order :eavt)))
    (is-true (btree-empty-p tree))
    (is-false (btree-lookup tree '(1 :a "x" 0)))))

(test btree-insert-lookup
  "Insert then lookup returns the value."
  (let ((tree (make-btree :key-order :eavt)))
    (let ((tree1 (btree-insert tree '(1 :a "x" 0) "value-1")))
      (is (string= "value-1" (btree-lookup tree1 '(1 :a "x" 0)))))))

(test btree-insert-many
  "Insert many keys and look them all up."
  (let ((tree (make-btree :key-order :eavt)))
    (loop for i from 1 to 100 do
      (setf tree (btree-insert tree (list i :a i 0) (* i 10))))
    (loop for i from 1 to 100 do
      (is (= (* i 10) (btree-lookup tree (list i :a i 0)))))))

(test btree-insert-persists
  "Inserting into a B-tree does not modify the original."
  (let ((tree (make-btree :key-order :eavt)))
    (let ((tree1 (btree-insert tree '(1 :a "x" 0) "v1")))
      (is-false (btree-lookup tree '(1 :a "x" 0)))
      (is (string= "v1" (btree-lookup tree1 '(1 :a "x" 0)))))))

(test btree-update-existing
  "Inserting an existing key updates the value."
  (let ((tree (make-btree :key-order :eavt)))
    (let ((tree1 (btree-insert tree '(1 :a "x" 0) "old"))
          (tree2 (btree-insert tree '(1 :a "x" 0) "new")))
      (is (string= "old" (btree-lookup tree1 '(1 :a "x" 0))))
      (is (string= "new" (btree-lookup tree2 '(1 :a "x" 0)))))))

(test btree-range
  "RANGE returns all entries within [min, max]."
  (let ((tree (make-btree :key-order :eavt)))
    (loop for i from 1 to 10 do
      (setf tree (btree-insert tree (list i :a i 0) i)))
    (let ((results (btree-range tree '(3 :a 3 0) '(7 :a 7 0))))
      (is (= 5 (length results))))))

(test btree-delete
  "DELETE removes a key and returns a new tree."
  (let ((tree (make-btree :key-order :eavt)))
    (setf tree (btree-insert tree '(1 :a "x" 0) "v1"))
    (setf tree (btree-insert tree '(2 :a "y" 0) "v2"))
    (let ((tree2 (btree-delete tree '(1 :a "x" 0))))
      (is-false (btree-lookup tree2 '(1 :a "x" 0)))
      (is (string= "v2" (btree-lookup tree2 '(2 :a "y" 0))))
      ;; Original still has the key
      (is (string= "v1" (btree-lookup tree '(1 :a "x" 0)))))))

(test pbtree-snapshot
  "PBTREE-SNAPSHOT captures the root for historical queries."
  (let ((tree (make-pbtree :key-order :eavt)))
    (setf tree (pbtree-insert tree '(1 :a "x" 0) "v1"))
    (let ((snap (pbtree-snapshot tree)))
      (setf tree (pbtree-insert tree '(2 :a "y" 0) "v2"))
      ;; The snapshot should still only see the first insert
      (is (string= "v1" (btree-lookup (make-instance 'btree :root snap :key-order :eavt) '(1 :a "x" 0))))
      (is-false (btree-lookup (make-instance 'btree :root snap :key-order :eavt) '(2 :a "y" 0))))))

;; ── Encrypted block store tests ──

(test encrypted-block-store-put-get
  "Encrypted block store: PUT then GET returns the original plaintext."
  (let* ((key (kairos/crypto:derive-keys (kairos/crypto:generate-master-secret)))
         (backend (make-memory-block-store))
         (store (make-encrypted-block-store backend key))
         (data (ironclad:ascii-string-to-byte-array "Secret block data")))
    (let ((id (block-store-put store data)))
      (is (block-store-exists-p store id))
      (let ((retrieved (block-store-get store id)))
        (is (equalp data retrieved))))))

(test encrypted-block-store-stores-ciphertext
  "Encrypted block store: the underlying backend stores ciphertext, not plaintext."
  (let* ((key (kairos/crypto:derive-keys (kairos/crypto:generate-master-secret)))
         (backend (make-memory-block-store))
         (store (make-encrypted-block-store backend key))
         (data (ironclad:ascii-string-to-byte-array "Secret block data")))
    (let ((id (block-store-put store data)))
      ;; The backend should have ciphertext, not plaintext
      (let ((stored (block-store-get backend id)))
        (is-true stored)
        (is (not (equalp data stored)))))))

(test encrypted-block-store-dedup-works
  "Encrypted block store: same plaintext produces same block-id (dedup)."
  (let* ((key (kairos/crypto:derive-keys (kairos/crypto:generate-master-secret)))
         (backend (make-memory-block-store))
         (store (make-encrypted-block-store backend key))
         (data (ironclad:ascii-string-to-byte-array "Dedup test")))
    (let ((id1 (block-store-put store data))
          (id2 (block-store-put store data)))
      (is (block-id= id1 id2)))))

(test encrypted-block-store-delete
  "Encrypted block store: DELETE removes the block."
  (let* ((key (kairos/crypto:derive-keys (kairos/crypto:generate-master-secret)))
         (backend (make-memory-block-store))
         (store (make-encrypted-block-store backend key))
         (data (ironclad:ascii-string-to-byte-array "Temp data")))
    (let ((id (block-store-put store data)))
      (block-store-delete store id)
      (is-false (block-store-get store id)))))

;; ── Encrypted WAL tests ──

(defun make-test-datom ()
  "Create a simple datom for WAL testing."
  (kairos/datom:make-datom 1 :test/attr "value" 0 t))

(test encrypted-wal-append-read
  "Encrypted WAL: append then read returns the same records."
  (let* ((key (kairos/crypto:derive-keys (kairos/crypto:generate-master-secret)))
         (path "/tmp/kairos-test-enc-wal.bin")
         (wal (make-wal path :encryption-key key)))
    (unwind-protect
         (progn
           (wal-append wal (list (make-test-datom)))
           (wal-append wal (list (make-test-datom)))
           (let ((records (wal-read wal)))
             (is (= (length records) 2))
             (is (= (tx-record-id (first records)) 1))
             (is (= (tx-record-id (second records)) 2))))
      (wal-close wal)
      (delete-file path))))

(test wal-rejects-wrong-key-and-malformed-frames
  (uiop:with-temporary-file (:pathname path)
    (flet ((key () (kairos/crypto:derive-keys (kairos/crypto:generate-master-secret))))
      (let ((wal (make-wal path :encryption-key (key))))
        (unwind-protect (wal-append wal (list (make-test-datom)))
          (wal-close wal)))
      (signals kairos/crypto:decryption-failed (make-wal path :encryption-key (key)))))
  (uiop:with-temporary-file (:pathname path :stream out :element-type '(unsigned-byte 8))
    (write-sequence #(0 0 0 1 0) out)
    :close-stream
    (signals error (make-wal path))))

(test encrypted-wal-stores-ciphertext
  "Encrypted WAL: the file on disk contains ciphertext, not plaintext."
  (let* ((key (kairos/crypto:derive-keys (kairos/crypto:generate-master-secret)))
         (path "/tmp/kairos-test-enc-wal-raw.bin")
         (wal (make-wal path :encryption-key key)))
    (unwind-protect
         (progn
           (wal-append wal (list (make-test-datom)))
           ;; Read the raw file bytes and check it doesn't contain plaintext
           (with-open-file (stream path :element-type '(unsigned-byte 8))
             (let ((data (make-array (file-length stream)
                                     :element-type '(unsigned-byte 8))))
               (read-sequence data stream)
               ;; The attribute name :test/attr should NOT appear in plaintext
               (is (not (search (ironclad:ascii-string-to-byte-array "test/attr") data))))))
      (wal-close wal)
      (delete-file path))))

(test unencrypted-wal-still-works
  "WAL without encryption key still works (backwards compatibility)."
  (let* ((path "/tmp/kairos-test-plain-wal.bin")
         (wal (make-wal path)))
    (unwind-protect
         (progn
           (wal-append wal (list (make-test-datom)))
           (let ((records (wal-read wal)))
             (is (= (length records) 1))
             (is (= (tx-record-id (first records)) 1))))
      (wal-close wal)
      (delete-file path))))
