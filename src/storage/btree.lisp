;;;; src/storage/btree.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Persistent (immutable) B-trees over segments.

(in-package #:kairos/storage/btree)

(defclass btree-node ()
  ((keys      :reader node-keys :initarg :keys :initform (vector)
              :documentation "Sorted vector of keys at this node.")
   (children  :reader node-children :initarg :children :initform (vector)
              :documentation "Child node references (for internal nodes)
or block-ids (for leaf nodes pointing to segments).")
   (leaf-p    :reader node-leaf-p :initarg :leaf-p :initform t
              :documentation "T if this is a leaf node, NIL if internal."))
  (:documentation
   "A node in a persistent B-tree.  Nodes are immutable; modifications
produce new nodes sharing structure with the originals."))

(defun make-leaf-node (keys children)
  "Create a leaf node with KEYS and CHILDREN (key→value pairs)."
  (make-instance 'btree-node :keys keys :children children :leaf-p t))

(defun make-internal-node (keys children)
  "Create an internal node with KEYS (separator keys) and CHILDREN
(child nodes)."
  (make-instance 'btree-node :keys keys :children children :leaf-p nil))

(defclass btree ()
  ((root       :initarg :root :accessor btree-root
               :documentation "Root node of the tree.")
   (key-order  :initarg :key-order :reader btree-key-order
               :initform :eavt
               :documentation "Sort order keyword (:EAVT, :AEVT, :AVET, :VAET)."))
  (:documentation
   "A B-tree organizing index segments into a searchable structure.
The tree is persistent: inserts produce a new root, leaving the
previous tree intact for as-of queries."))

(defun make-btree (&key (key-order :eavt))
  "Create a new empty BTREE with the given KEY-ORDER."
  (make-instance 'btree :root nil :key-order key-order))

(defun btree-empty-p (btree)
  "Return T if BTREE has no entries."
  (null (btree-root btree)))

(defun btree-insert (btree key value)
  "Insert KEY → VALUE into BTREE and return a new BTREE.
The original tree is unchanged."
  (let ((new-root (node-insert (btree-root btree) key value)))
    (make-instance 'btree
                   :root new-root
                   :key-order (btree-key-order btree))))

(defun node-insert (node key value)
  "Insert KEY → VALUE into NODE and return a new node (or two nodes
if a split propagates to the root)."
  (if (null node)
      ;; Empty tree: create a single leaf with one entry
      (make-leaf-node (vector key) (vector value))
      (multiple-value-bind (new-node split-key split-child)
          (node-insert-rec node key value)
        (if split-child
            ;; Root split: create new internal node
            (make-internal-node (vector split-key)
                                (vector new-node split-child))
            new-node))))

(defun node-insert-rec (node key value)
  "Insert KEY → VALUE into NODE.
Returns (VALUES new-node split-key split-child).
If the node splits, SPLIT-KEY and SPLIT-CHILD are non-NIL."
  (if (node-leaf-p node)
      (leaf-insert node key value)
      (internal-insert node key value)))

(defun leaf-insert (node key value)
  "Insert into a leaf node.  Returns (VALUES new-node split-key split-child)."
  (let* ((keys (node-keys node))
         (children (node-children node))
         (count (length keys))
         (pos (find-insert-position keys key)))
    (if (and (< pos count) (key-equal-p (aref keys pos) key))
        ;; Update existing key
        (let ((new-children (copy-array children)))
          (setf (aref new-children pos) value)
          (values (make-leaf-node keys new-children) nil nil))
        ;; Insert new key
        (let ((new-keys (insert-at keys key pos))
              (new-children (insert-at children value pos)))
          (if (>= (1+ count) *btree-order*)
              ;; Split
              (leaf-split new-keys new-children)
              (values (make-leaf-node new-keys new-children) nil nil))))))

(defun leaf-split (keys children)
  "Split a leaf into two.  Returns (VALUES left-node split-key right-node)."
  (let* ((count (length keys))
         (mid (floor count 2))
         (left-keys (subseq keys 0 mid))
         (left-children (subseq children 0 mid))
         (right-keys (subseq keys mid))
         (right-children (subseq children mid))
         (split-key (aref right-keys 0)))
    (values (make-leaf-node left-keys left-children)
            split-key
            (make-leaf-node right-keys right-children))))

(defun internal-insert (node key value)
  "Insert into an internal node.  Returns (VALUES new-node split-key split-child)."
  (let* ((keys (node-keys node))
         (children (node-children node))
         (pos (find-child-position keys key)))
    (multiple-value-bind (new-child split-key split-right)
        (node-insert-rec (aref children pos) key value)
      (if split-right
          ;; Child split: insert separator key and new child
          (let ((new-keys (insert-at keys split-key pos))
                (new-children (replace-at children new-child pos)))
            (setf new-children (insert-at new-children split-right (1+ pos)))
            (if (>= (length new-children) *btree-order*)
                ;; This node also needs to split
                (internal-split new-keys new-children)
                (values (make-internal-node new-keys new-children) nil nil)))
          ;; No split: just replace the child
          (let ((new-children (replace-at children new-child pos)))
            (values (make-internal-node keys new-children) nil nil))))))

(defun internal-split (keys children)
  "Split an internal node.  Returns (VALUES left-node split-key right-node)."
  (let* ((count (length children))
         (mid (floor count 2))
         (left-keys (subseq keys 0 (1- mid)))
         (left-children (subseq children 0 mid))
         (split-key (aref keys (1- mid)))
         (right-keys (subseq keys mid))
         (right-children (subseq children mid)))
    (values (make-internal-node left-keys left-children)
            split-key
            (make-internal-node right-keys right-children))))

(defun find-insert-position (keys key)
  "Find the position in KEYS where KEY should be inserted (binary search)."
  (let ((lo 0) (hi (length keys)))
    (loop while (< lo hi) do
      (let ((mid (floor (+ lo hi) 2)))
        (if (key-less-p (aref keys mid) key)
            (setf lo (1+ mid))
            (setf hi mid))))
    lo))

(defun find-child-position (keys key)
  "Find which child to descend into for KEY.
In a B-tree where separator keys live in the right child, we need the
first position where keys[pos] > key (not >=), so that an exact match
with a separator goes to the right child."
  (let ((lo 0) (hi (length keys)))
    (loop while (< lo hi) do
      (let ((mid (floor (+ lo hi) 2)))
        (if (key-less-p-or-equal (aref keys mid) key)
            (setf lo (1+ mid))
            (setf hi mid))))
    lo))

(defun btree-lookup (btree key)
  "Look up KEY in BTREE and return its value, or NIL if not found."
  (when (btree-root btree)
    (node-lookup (btree-root btree) key)))

(defun node-lookup (node key)
  "Look up KEY in NODE and return its value, or NIL."
  (if (node-leaf-p node)
      (leaf-lookup node key)
      (let ((pos (find-child-position (node-keys node) key)))
        (node-lookup (aref (node-children node) pos) key))))

(defun leaf-lookup (node key)
  "Look up KEY in a leaf NODE."
  (let* ((keys (node-keys node))
         (children (node-children node))
         (count (length keys))
         (pos (find-insert-position keys key)))
    (when (and (< pos count) (key-equal-p (aref keys pos) key))
      (aref children pos))))

(defun btree-range (btree min max)
  "Return all (key . value) pairs in BTREE with keys in [MIN, MAX]."
  (when (btree-root btree)
    (node-range (btree-root btree) min max)))

(defun node-range (node min max)
  "Collect all (key . value) pairs in NODE with keys in [MIN, MAX]."
  (if (node-leaf-p node)
      (leaf-range node min max)
      (let ((results '()))
        (dotimes (i (length (node-children node)) (nreverse results))
          (let ((child (aref (node-children node) i)))
            ;; Check if this child could contain keys in [min, max]
            (when (node-may-contain-p child min max)
              (setf results (nconc (nreverse (node-range child min max))
                                   results))))))))

(defun leaf-range (node min max)
  "Collect (key . value) pairs from a leaf within [MIN, MAX]."
  (let* ((keys (node-keys node))
         (children (node-children node))
         (results '()))
    (dotimes (i (length keys) (nreverse results))
      (let ((key (aref keys i)))
        (when (and (key-less-p-or-equal min key)
                   (key-less-p-or-equal key max))
          (push (cons key (aref children i)) results))))))

(defun node-may-contain-p (node min max)
  "Heuristic: return T if NODE might contain keys in [MIN, MAX].
For leaves, we check the first and last keys.  For internal nodes,
we always return T (conservative - correctness over speed)."
  (if (node-leaf-p node)
      (let ((keys (node-keys node)))
        (when (> (length keys) 0)
          (let ((first-key (aref keys 0))
                (last-key (aref keys (1- (length keys)))))
            (and (key-less-p-or-equal min last-key)
                 (key-less-p-or-equal first-key max)))))
      t))

(defun btree-delete (btree key)
  "Remove KEY from BTREE and return a new BTREE.
The original tree is unchanged.  Does not rebalance - for simplicity,
deletion only removes from leaf nodes.  Rebalancing is deferred to
compaction."
  (if (null (btree-root btree))
      btree
      (let ((new-root (node-delete (btree-root btree) key)))
        (make-instance 'btree
                       :root new-root
                       :key-order (btree-key-order btree)))))

(defun node-delete (node key)
  "Delete KEY from NODE and return a new node (or NIL if empty)."
  (if (node-leaf-p node)
      (leaf-delete node key)
      (let* ((keys (node-keys node))
             (children (node-children node))
             (pos (find-child-position keys key)))
        (let ((new-child (node-delete (aref children pos) key)))
          (if (null new-child)
              ;; Child became empty: remove it and its separator
              (let ((new-keys (remove-at keys (1- pos)))
                    (new-children (remove-at children pos)))
                (if (zerop (length new-children))
                    nil
                    (make-internal-node new-keys new-children)))
              (let ((new-children (replace-at children new-child pos)))
                (make-internal-node keys new-children)))))))

(defun leaf-delete (node key)
  "Delete KEY from a leaf NODE.  Returns new node or NIL if empty."
  (let* ((keys (node-keys node))
         (children (node-children node))
         (pos (find-insert-position keys key)))
    (if (and (< pos (length keys)) (key-equal-p (aref keys pos) key))
        (let ((new-keys (remove-at keys pos))
              (new-children (remove-at children pos)))
          (if (zerop (length new-keys))
              nil
              (make-leaf-node new-keys new-children)))
        node))) ; Key not found, return unchanged

;; ── Persistent B-tree (immutable interface) ──

(defclass persistent-btree (btree)
  ()
  (:documentation
   "A persistent (fully immutable) B-tree.

Every mutating operation (PBTREE-INSERT, PBTREE-DELETE) returns a new
PERSISTENT-BTREE that shares structure with the old one where
possible.  The old tree remains valid and can be used for as-of
queries.  PBTREE-SNAPSHOT captures the current root for later
historical querying."))

(defun make-pbtree (&key (key-order :eavt))
  "Create a new empty PERSISTENT-BTREE."
  (make-instance 'persistent-btree :root nil :key-order key-order))

(defun pbtree-insert (btree key value)
  "Insert KEY → VALUE into PERSISTENT-BTREE and return a new tree.
The original is unchanged."
  (btree-insert btree key value))

(defun pbtree-lookup (btree key)
  "Look up KEY in PERSISTENT-BTREE and return its value, or NIL."
  (btree-lookup btree key))

(defun pbtree-range (btree min max)
  "Return all (key . value) pairs in PERSISTENT-BTREE with keys in
[MIN, MAX]."
  (btree-range btree min max))

(defun pbtree-snapshot (btree)
  "Return the current root node of PERSISTENT-BTREE.
The snapshot can be used to query the database as-of this point in
time, even after further inserts have produced new roots."
  (btree-root btree))

;; ── Key comparison ──
;;
;; Keys in the B-tree are the sort keys from datoms (lists).
;; We compare them element-wise.

(defun key-less-p (k1 k2)
  "Return T if key K1 < K2.
Keys are lists compared element-wise.  NIL as an element is treated as
less than any non-NIL value (useful for wildcard lower bounds in range
queries).  T as an element is treated as greater than any non-T value
(useful for wildcard upper bounds)."
  (cond
    ((and (null k1) (null k2)) nil)
    ((null k1) t)
    ((null k2) nil)
    (t
     (let ((e1 (car k1)) (e2 (car k2)))
       (cond
         ;; nil element = less than everything
         ((null e1) (if (null e2)
                        (key-less-p (cdr k1) (cdr k2))
                        t))
         ((null e2) nil)
         ;; t element = greater than everything (except another t)
         ((eq e1 t) (if (eq e2 t)
                        (key-less-p (cdr k1) (cdr k2))
                        nil))
         ((eq e2 t) t)
         ;; same-type comparisons
         ((and (numberp e1) (numberp e2))
          (cond
            ((< e1 e2) t)
            ((> e1 e2) nil)
            (t (key-less-p (cdr k1) (cdr k2)))))
         ((and (symbolp e1) (symbolp e2))
          (cond
            ((string-lessp e1 e2) t)
            ((string-greaterp e1 e2) nil)
            (t (key-less-p (cdr k1) (cdr k2)))))
         ((and (stringp e1) (stringp e2))
          (cond
            ((string-lessp e1 e2) t)
            ((string-greaterp e1 e2) nil)
            (t (key-less-p (cdr k1) (cdr k2)))))
         ;; mixed types: compare by string representation
         (t
          (let ((s1 (princ-to-string e1))
                (s2 (princ-to-string e2)))
            (cond
              ((string-lessp s1 s2) t)
              ((string-greaterp s1 s2) nil)
              (t (key-less-p (cdr k1) (cdr k2)))))))))))

(defun key-equal-p (k1 k2)
  "Return T if keys K1 and K2 are equal."
  (equalp k1 k2))

(defun key-less-p-or-equal (k1 k2)
  "Return T if K1 <= K2."
  (or (key-less-p k1 k2) (key-equal-p k1 k2)))

;; ── Array utilities ──

(defun copy-array (arr)
  "Return a fresh copy of array ARR."
  (let ((copy (make-array (length arr) :adjustable t :fill-pointer nil)))
    (replace copy arr)
    copy))

(defun insert-at (arr item pos)
  "Return a new array with ITEM inserted at POS in ARR."
  (let* ((len (length arr))
         (new (make-array (1+ len) :adjustable t :fill-pointer nil)))
    (replace new arr :end1 pos :end2 pos)
    (setf (aref new pos) item)
    (replace new arr :start1 (1+ pos) :start2 pos)
    new))

(defun remove-at (arr pos)
  "Return a new array with the element at POS removed."
  (let* ((len (length arr))
         (new (make-array (1- len) :adjustable t :fill-pointer nil)))
    (replace new arr :end1 pos :end2 pos)
    (replace new arr :start1 pos :start2 (1+ pos))
    new))

(defun replace-at (arr item pos)
  "Return a new array with ITEM at POS (replacing the old element)."
  (let ((new (copy-array arr)))
    (setf (aref new pos) item)
    new))

(defparameter *btree-order* 64
  "Maximum number of children per B-tree node before splitting.
Higher values mean flatter trees but more memory per node.")

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'btree-root 'function)
      "Return the root node of BTREE.")

(setf (documentation 'btree-key-order 'function)
      "Return the key comparison function used by BTREE (e.g. #'lex-compare).")

(setf (documentation 'node-keys 'function)
      "Return the vector of keys stored in NODE.")

(setf (documentation 'node-children 'function)
      "Return the vector of child nodes of NODE (empty for leaf nodes).")

(setf (documentation 'node-leaf-p 'function)
      "Return T if NODE is a leaf node (has no children).")
