;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; Entity-range partitions under one immutable basis and one writer.

(in-package #:kairos/paging)

(defclass range-tree (kairos/storage/btree:btree)
  ((cuts :reader range-cuts :initarg :cuts)
   (parts :reader range-parts :initarg :parts)))

(defun partition-number (cuts entity)
  (or (position-if (lambda (cut) (< entity cut)) cuts) (length cuts)))

(defun key-part (tree key)
  (partition-number (range-cuts tree)
                    (ecase (kairos/storage/btree:btree-key-order tree)
                      (:eavt (first key)) (:aevt (second key))
                      ((:avet :vaet) (third key)))))

(defmethod roots-loaded-p ((tree range-tree))
  (every #'roots-loaded-p (range-parts tree)))

(defmethod kairos/storage/btree:btree-empty-p ((tree range-tree))
  (every #'kairos/storage/btree:btree-empty-p (range-parts tree)))

(defmethod kairos/storage/btree:btree-lookup ((tree range-tree) key)
  (kairos/storage/btree:btree-lookup (aref (range-parts tree) (key-part tree key)) key))

(defmethod kairos/storage/btree:btree-range ((tree range-tree) min max)
  ;; Only EAVT has an entity prefix. For secondary indexes merge sorted
  ;; runs before projection, ordering or limiting, not after the query.
  (let* ((by-entity (eq :eavt (kairos/storage/btree:btree-key-order tree)))
         (parts (range-parts tree))
         (start (if (and by-entity (integerp (first min))) (key-part tree min) 0))
         (end (if (and by-entity (integerp (first max))) (key-part tree max) (1- (length parts))))
         (rows nil))
    (loop for i from start to end
          for run = (kairos/storage/btree:btree-range (aref parts i) min max)
          do (setf rows (if by-entity (nconc rows run)
                            (merge 'list rows run #'kairos/storage/btree:key-less-p :key #'car))))
    rows))

(defmethod kairos/storage/btree:btree-root ((tree range-tree))
  "Flatten only for standalone serialization or explicit eviction to one store."
  (kairos/storage/btree:btree-root
   (kairos/storage/btree:btree-bulk-insert
    (kairos/storage/btree:make-btree :key-order (kairos/storage/btree:btree-key-order tree))
    (kairos/storage/btree:btree-range tree '(nil nil nil nil) '(t t t t)))))

(defun with-parts (tree parts)
  (make-instance 'range-tree :cuts (range-cuts tree) :parts parts
                 :key-order (kairos/storage/btree:btree-key-order tree)))

(defmethod kairos/storage/btree:btree-bulk-insert ((tree range-tree) pairs)
  (let* ((parts (copy-seq (range-parts tree)))
         (buckets (make-array (length parts) :initial-element nil)))
    (dolist (pair pairs) (push pair (aref buckets (key-part tree (car pair)))))
    (loop for batch across buckets for i from 0 when batch do
      (setf (aref parts i) (kairos/storage/btree:btree-bulk-insert
                            (aref parts i) (nreverse batch))))
    (with-parts tree parts)))

(defmethod kairos/storage/btree:btree-insert ((tree range-tree) key value)
  (kairos/storage/btree:btree-bulk-insert tree (list (cons key value))))

(defmethod kairos/storage/btree:btree-delete ((tree range-tree) key)
  (let ((parts (copy-seq (range-parts tree))) (i (key-part tree key)))
    (setf (aref parts i) (kairos/storage/btree:btree-delete (aref parts i) key))
    (with-parts tree parts)))

(defun basis-shard (basis cuts stores &key (cache-capacity 1024))
  "Partition a full BASIS across one block store per entity range.
CUTS are increasing lower bounds for the second and subsequent ranges.
For example, '(100 200) routes 0..99, 100..199 and 200+ to three stores.
Writes copy affected paths in memory. Call again to persist a new snapshot."
  (check-type basis kairos/transactor:basis)
  (unless (and (= (length stores) (1+ (length cuts)))
               (every (lambda (n) (typep n '(unsigned-byte 64))) cuts)
               (or (null cuts) (apply #'< 0 cuts)))
    (error "Expected increasing positive cuts and one store per range."))
  (let* ((cuts (copy-list cuts))
         (schema (kairos/transactor:basis-schema basis))
         (head (kairos/transactor:basis-tx-id basis))
         (groups (make-array (length stores) :initial-element nil)))
    (dolist (d (kairos/transactor:view-scan-datoms (kairos/transactor:db-history basis)))
      (push d (aref groups (partition-number cuts (kairos/datom:datom-e d)))))
    (let ((shards (map 'vector
                       (lambda (group store)
                         (basis-evict (kairos/checkpoint:build-basis-from-datoms group schema head)
                                      store :cache-capacity cache-capacity))
                       groups stores)))
      (kairos/transactor:make-basis
       :schema schema :tx-id head :stats (kairos/transactor:basis-stats basis)
       :times (kairos/transactor::basis-times basis)
       :fulltext (kairos/transactor:basis-fulltext basis)
       :indexes
       (loop for (order . class) in *index-classes*
             for parts = (map 'vector (lambda (shard)
                                        (index-tree (kairos/transactor:basis-index shard order) order))
                              shards)
             collect order
             collect (make-instance class :tree (make-instance 'range-tree
                                                    :cuts cuts :parts parts :key-order order)))))))
