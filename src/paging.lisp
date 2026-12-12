;;;; src/paging.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Paged segments: demand-loaded index trees. BASIS-EVICT
;;;; serializes a basis's four index B-trees into the content-addressed
;;;; block store and replaces them with LAZY-BTREE proxies; the first
;;;; access after eviction materializes the tree through the block
;;;; store. The buffer-pool idea from Database Internals (Petrov,
;;;; ch. 3-4), adapted: the store is the pool, block-ids are page
;;;; numbers, and eviction is explicit (the transactor is the only
;;;; writer, so no dirty-page writeback is needed: trees are
;;;; immutable).
;;;;
;;;; What this buys: a database larger than the heap. The hot
;;;; transactor keeps the current basis; everything else (old bases
;;;; kept for time travel, peers with their own views) can be
;;;; evicted, and reads pay only for the trees they touch.

(in-package #:kairos/paging)

;; ── B-tree serialization ──

(defun serialize-node (node)
  "One NODE as conspack-encodable data: leaves carry their datoms
encoded (the sort keys are re-derived on load, halving the payload);
internal nodes carry separator keys and encoded children."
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

;; ── The lazy proxy ──

(defclass lazy-btree (kairos/storage/btree:btree)
  ((block-id :initarg :block-id :reader lazy-btree-block-id
     :documentation "The content-addressed id of the serialized tree.")
   (store :initarg :store :reader lazy-btree-store
     :documentation "The block store the tree loads from.")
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
  (when (and (null (slot-value tree 'kairos/storage/btree::root))
             (lazy-btree-block-id tree))
    ;; Materialize: fetch the block, rebuild the nodes, cache the
    ;; root. The block store is the buffer pool; this is the miss.
    (setf (slot-value tree 'kairos/storage/btree::root)
          (kairos/storage/btree:btree-root
            (deserialize-btree
              (kairos/storage/block:block-store-get
                (lazy-btree-store tree)
                (lazy-btree-block-id tree)))))
    (setf (lazy-btree-loaded-p tree) t))
  (call-next-method))

(defun make-lazy-btree (block-id store &key (key-order :eavt))
  "An unmaterialized BTREE proxy for BLOCK-ID in STORE."
  (make-instance 'lazy-btree
                 :root nil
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

(defun basis-evict (basis store)
  "Return a new BASIS whose four index trees are serialized into
STORE and replaced with lazy proxies: the basis's memory footprint
drops to the proxies, and the first query through it reloads only
what it touches. The transactor's CURRENT basis should not be
evicted (writes need the hot tree); evict old bases kept for time
travel, or a peer's snapshot. BASIS-EVICT itself is not free: it
walks every node once to serialize."
  (let ((new-indexes
          (loop for (keyword . class) in *index-classes*
                for index = (kairos/transactor:basis-index basis keyword)
                for tree = (index-tree index keyword)
                collect keyword
                collect (if (typep tree 'lazy-btree)
                            index ; already cold
                            (let* ((octets (serialize-btree tree))
                                   (id (kairos/storage/block:block-store-put
                                        store octets)))
                              (make-instance class
                                             :tree (make-lazy-btree
                                                    id store
                                                    :key-order keyword)))))))
    (kairos/transactor:make-basis
      :tx-id (kairos/transactor:basis-tx-id basis)
      :indexes new-indexes
      :schema (kairos/transactor:basis-schema basis)
      :stats (kairos/transactor:basis-stats basis)
      :fulltext (kairos/transactor:basis-fulltext basis))))

(defun basis-loaded-p (basis)
  "Whether every index tree of BASIS is materialized in memory: no
unloaded lazy proxies remain."
  (loop for (keyword . class) in *index-classes*
        for tree = (index-tree
                    (kairos/transactor:basis-index basis keyword)
                    keyword)
        always (if (typep tree 'lazy-btree)
                   (lazy-btree-loaded-p tree)
                   t)))
