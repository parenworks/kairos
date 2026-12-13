;;;; src/paging.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Snapshot paging inspired by Database Internals (Petrov). Roots
;;;; are loaded once. Descendants go through a shared, bounded LRU.

(in-package #:kairos/paging)

;; ── B-tree serialization ──

(defun serialize-node (node)
  "One NODE as conspack-encodable data: leaves carry their datoms
encoded (the sort keys are re-derived on load, halving the payload);
internal nodes carry separator keys and encoded children."
  (setf node (kairos/storage/btree:resolve-node node))
  (if (kairos/storage/btree:btree-node-leaf-p node)
      (list :leaf
            (map 'vector
                 #'kairos/datom:encode-datom
                 (kairos/storage/btree:node-children node)))
      (list :internal
            (coerce (kairos/storage/btree:node-keys node) 'vector)
            (map 'vector #'serialize-node
                 (kairos/storage/btree:node-children node)))))

(defun deserialize-node (form key-order)
  "Rebuild one NODE (per SERIALIZE-NODE's format) for KEY-ORDER."
  (case (first form)
    (:leaf
     (let* ((encoded (second form))
            (datoms (map 'vector #'kairos/datom:decode-datom encoded))
            (keys (map 'vector
                       (lambda (d)
                         (kairos/datom:datom-key d key-order))
                       datoms)))
       (kairos/storage/btree:make-leaf-node keys datoms)))
    (:internal
     (kairos/storage/btree:make-internal-node
       (coerce (second form) 'simple-vector)
       (map 'vector
            (lambda (child) (deserialize-node child key-order))
            (third form))))
    (otherwise
     (error "Bad node form: ~S" (first form)))))

(defun serialize-btree (btree)
  "BTREE as conspack octets: the key order plus the root node."
  (conspack:encode
    (list (kairos/storage/btree:btree-key-order btree)
          (and (kairos/storage/btree:btree-root btree)
               (serialize-node (kairos/storage/btree:btree-root btree))))))

(defun deserialize-btree (octets)
  "Rebuild a BTREE from SERIALIZE-BTREE's octets."
  (destructuring-bind (key-order root-form)
      (conspack:decode octets)
    (make-instance 'kairos/storage/btree:btree
                   :key-order key-order
                   :root (and root-form
                              (deserialize-node root-form key-order)))))

(defstruct page-ref id store cache order)

(defun store-page (node order store)
  "Store children before the parent. Unchanged references in the same
store already have durable addresses, so only modified paths need encoding."
  (when (typep node 'page-ref)
    (when (eq store (page-ref-store node))
      (return-from store-page (page-ref-id node)))
    (setf node (kairos/storage/btree:resolve-node node)))
  (let ((form
          (cond ((null node) nil)
                ((kairos/storage/btree:node-leaf-p node) (serialize-node node))
                (t (list :branch (kairos/storage/btree:node-keys node)
                         (map 'vector
                              (lambda (child)
                                (kairos/storage/block:block-id-hash
                                 (store-page child order store)))
                              (kairos/storage/btree:node-children node)))))))
    (kairos/storage/block:block-store-put
     store (conspack:encode (list :kairos-page 1 order form)))))

(defun read-page (id store cache order)
  (let* ((bytes (or (kairos/storage/block:block-store-get-verified store id)
                    (error "Missing snapshot page ~A" (kairos/storage/block:block-id-string id))))
         (record (conspack:decode bytes)))
    ;; MAKE-LAZY-BTREE also accepts the original standalone tree format.
    (when (eq (first record) order)
      (return-from read-page (and (second record) (deserialize-node (second record) order))))
    (destructuring-bind (magic version stored-order form) record
      (unless (and (eq magic :kairos-page) (eql version 1) (eq order stored-order))
        (error "Invalid page format or index order for ~S." order))
      (cond ((null form) nil)
            ((eq (first form) :leaf) (deserialize-node form order))
            ((and (eq (first form) :branch)
                  (= (1+ (length (second form))) (length (third form))))
             (kairos/storage/btree:make-internal-node
              (coerce (second form) 'simple-vector)
              (map 'vector (lambda (digest)
                             (make-page-ref :id (kairos/storage/block:make-block-id% digest)
                                            :store store :cache cache :order order))
                   (third form))))
            (t (error "Malformed snapshot page."))))))

(defmethod kairos/storage/btree:load-node ((ref page-ref))
  (let ((cache (page-ref-cache ref)))
    (or (kairos/cache:cache-get cache ref)
        (let ((node (or (read-page (page-ref-id ref) (page-ref-store ref)
                                   cache (page-ref-order ref))
                        (error "Empty child page."))))
          (kairos/cache:cache-put cache ref node)
          node))))

(defclass lazy-btree (kairos/storage/btree:btree)
  ((block-id :initarg :block-id :reader lazy-btree-block-id
     :documentation "The content-addressed id of the root page.")
   (store :initarg :store :reader lazy-btree-store
     :documentation "The block store the tree loads from.")
   (lock :reader root-lock :initform (bt:make-lock "snapshot-root"))
   (cache :reader page-cache :initarg :cache)
   (loaded-p :accessor lazy-btree-loaded-p :initform nil
     :documentation "Whether the root has been materialized from the
store (an empty tree stays loaded once read: there is nothing
left to fetch)."))
  (:documentation
   "A B-tree proxy whose root materializes from the block store on
first access. Transparent: every B-tree entry point (LOOKUP, RANGE,
INSERT, BULK-INSERT, EMPTY-P) begins by reading BTREE-ROOT, and the
:AROUND method below loads the tree first. Writers produce ordinary
in-memory trees, so a lazy tree is read-mostly: the evicted basis it
came from stays cold until something reads it."))

(defmethod kairos/storage/btree:btree-root :around ((tree lazy-btree))
  (bt:with-lock-held ((root-lock tree))
    (unless (lazy-btree-loaded-p tree)
      (setf (kairos/storage/btree:btree-root tree)
            (read-page (lazy-btree-block-id tree) (lazy-btree-store tree)
                       (page-cache tree) (kairos/storage/btree:btree-key-order tree))
            (lazy-btree-loaded-p tree) t)))
  (call-next-method))

(defun make-lazy-btree (block-id store &key (key-order :eavt) (cache (kairos/cache:make-cache)))
  "An unmaterialized BTREE proxy for BLOCK-ID in STORE."
  (make-instance 'lazy-btree
                 :root nil
                 :cache cache
                 :key-order key-order
                 :block-id block-id
                 :store store))

;; ── Basis eviction ──

(defparameter *index-classes*
  '((:eavt . kairos/index/eavt:eavt-index)
    (:aevt . kairos/index/aevt:aevt-index)
    (:avet . kairos/index/avet:avet-index)
    (:vaet . kairos/index/vaet:vaet-index))
  "Keyword to index class name: BASIS-EVICT rebuilds each slot with a
lazy tree under the same class.")

(defun index-tree (index keyword)
  "The index object's B-tree, through its class-specific reader (the
TREE slot is package-qualified per index class)."
  (ecase keyword
    (:eavt (kairos/index/eavt:eavt-tree index))
    (:aevt (kairos/index/aevt:aevt-tree index))
    (:avet (kairos/index/avet:avet-tree index))
    (:vaet (kairos/index/vaet:vaet-tree index))))

(defun basis-evict (basis store &key (cache-capacity 1024))
  "Return a cold snapshot with four lazy roots and at most CACHE-CAPACITY
cached child pages. Metadata and full-text candidates remain resident."
  (check-type cache-capacity (integer 1 *))
  (let* ((cache (kairos/cache:make-cache :capacity cache-capacity))
         (new-indexes
          (loop for (keyword . class) in *index-classes*
                for index = (kairos/transactor:basis-index basis keyword)
                for tree = (index-tree index keyword)
                for id = (if (and (typep tree 'lazy-btree)
                                  (eq store (lazy-btree-store tree)))
                             (lazy-btree-block-id tree)
                             (store-page (kairos/storage/btree:btree-root tree) keyword store))
                collect keyword
                collect (make-instance class :tree (make-lazy-btree
                                                   id store :key-order keyword :cache cache)))))
    (kairos/transactor:make-basis
      :tx-id (kairos/transactor:basis-tx-id basis)
      :times (kairos/transactor::basis-times basis)
      :indexes new-indexes
      :schema (kairos/transactor:basis-schema basis)
      :stats (kairos/transactor:basis-stats basis)
      :fulltext (kairos/transactor:basis-fulltext basis))))

(defgeneric roots-loaded-p (tree)
  (:method ((tree kairos/storage/btree:btree)) t)
  (:method ((tree lazy-btree)) (lazy-btree-loaded-p tree)))

(defun basis-loaded-p (basis)
  "Whether every index root of BASIS has been loaded, independent of the LRU."
  (loop for (keyword . class) in *index-classes*
        for tree = (index-tree
                    (kairos/transactor:basis-index basis keyword)
                    keyword)
        always (roots-loaded-p tree)))
