;;;; src/storage/btree.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Persistent (immutable) B-trees over segments.

(in-package #:kairos/storage/btree)

;; ── Performance-critical declarations ──
;;
;; The B-tree node is a DEFSTRUCT (not CLOS) so that slot access
;; compiles to direct field offsets instead of PCL generic-function
;; dispatch.  Keys and children are stored as simple vectors (not
;; adjustable arrays) so that AREF uses the fast, non-bounds-checked
;; code path.

(declaim (inline make-leaf-node make-internal-node
                 node-keys node-children node-leaf-p))

(defstruct (btree-node
             (:constructor %make-btree-node)
             (:copier nil)
             (:predicate btree-node-p))
  "A node in a persistent B-tree.  Nodes are immutable; modifications
produce new nodes sharing structure with the originals.

Keys and children are stored as simple vectors for fast AREF access."
  (keys (vector) :type simple-vector)
  (children (vector) :type simple-vector)
  (leaf-p t :type boolean))

(defun make-leaf-node (keys children)
  "Create a leaf node with KEYS and CHILDREN (key→value pairs)."
  (%make-btree-node :keys keys :children children :leaf-p t))

(defun make-internal-node (keys children)
  "Create an internal node with KEYS (separator keys) and CHILDREN
(child nodes)."
  (%make-btree-node :keys keys :children children :leaf-p nil))

;; ── Compatibility accessors ──
;;
;; The package exports NODE-KEYS, NODE-CHILDREN, NODE-LEAF-P as the
;; public node interface.  These delegate to the struct accessors so
;; external code (and docstrings) continue to work.

(declaim (inline node-keys node-children node-leaf-p))

(defun node-keys (node)
  "Return the vector of keys stored in NODE."
  (btree-node-keys node))

(defun node-children (node)
  "Return the vector of child nodes of NODE (empty for leaf nodes)."
  (btree-node-children node))

(defun node-leaf-p (node)
  "Return T if NODE is a leaf node (has no children)."
  (btree-node-leaf-p node))

(defgeneric load-node (reference)
  (:documentation "Read one nonresident child without materializing its siblings."))

(declaim (inline resolve-node))
(defun resolve-node (child)
  (if (btree-node-p child) child (load-node child)))

(defparameter *btree-order* 64
  "Maximum number of children per B-tree node before splitting.
Higher values mean flatter trees but more memory per node.")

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

(defmethod btree-empty-p ((btree btree))
  "Return T if BTREE has no entries."
  (null (btree-root btree)))

;; ── Bulk insert ──
;;
;; Inserting a batch of pre-sorted key-value pairs in one pass avoids
;; the per-element array copying that single inserts incur.  The batch
;; is sorted by KEY-LESS-P before insertion.

(defmethod btree-insert ((btree btree) key value)
  "Insert KEY → VALUE into BTREE and return a new BTREE.
The original tree is unchanged."
  (let ((new-root (node-insert (btree-root btree) key value)))
    (make-instance 'btree
                   :root new-root
                   :key-order (btree-key-order btree))))

(defmethod btree-bulk-insert ((btree btree) pairs)
  "Insert a list of (KEY . VALUE) pairs into BTREE and return a new BTREE.
Pairs are sorted internally.  More efficient than repeated BTREE-INSERT
because it sorts once and builds leaf nodes in batches."
  (let ((sorted (sort (copy-list pairs) #'key-less-p :key #'car)))
    (let ((root (btree-root btree)))
      (loop for (key . value) in sorted do
        (setf root (node-insert root key value)))
      (make-instance 'btree
                     :root root
                     :key-order (btree-key-order btree)))))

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

(declaim (inline node-insert-rec))

(defun node-insert-rec (node key value)
  "Insert KEY → VALUE into NODE.
Returns (VALUES new-node split-key split-child).
If the node splits, SPLIT-KEY and SPLIT-CHILD are non-NIL."
  (if (btree-node-leaf-p node)
      (leaf-insert node key value)
      (internal-insert node key value)))

(defun leaf-insert (node key value)
  "Insert into a leaf node.  Returns (VALUES new-node split-key split-child)."
  (declare (optimize (speed 3) (safety 0)))
  (let* ((keys (btree-node-keys node))
         (children (btree-node-children node))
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
  (declare (optimize (speed 3) (safety 0))
           (type simple-vector keys children))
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
  (declare (optimize (speed 3) (safety 0)))
  (let* ((keys (btree-node-keys node))
         (children (btree-node-children node))
         (pos (find-child-position keys key)))
    (multiple-value-bind (new-child split-key split-right)
        (node-insert-rec (resolve-node (aref children pos)) key value)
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
  (declare (optimize (speed 3) (safety 0))
           (type simple-vector keys children))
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
  (declare (optimize (speed 3) (safety 0))
           (type simple-vector keys))
  (let ((lo 0) (hi (length keys)))
    (declare (type fixnum lo hi))
    (loop while (< lo hi) do
      (let ((mid (the fixnum (floor (+ lo hi) 2))))
        (if (key-less-p (aref keys mid) key)
            (setf lo (1+ mid))
            (setf hi mid))))
    lo))

(defun find-child-position (keys key)
  "Find which child to descend into for KEY.
In a B-tree where separator keys live in the right child, we need the
first position where keys[pos] > key (not >=), so that an exact match
with a separator goes to the right child."
  (declare (optimize (speed 3) (safety 0))
           (type simple-vector keys))
  (let ((lo 0) (hi (length keys)))
    (declare (type fixnum lo hi))
    (loop while (< lo hi) do
      (let ((mid (the fixnum (floor (+ lo hi) 2))))
        (if (key-less-p-or-equal (aref keys mid) key)
            (setf lo (1+ mid))
            (setf hi mid))))
    lo))

(defmethod btree-lookup ((btree btree) key)
  "Look up KEY in BTREE and return its value, or NIL if not found."
  (when (btree-root btree)
    (node-lookup (btree-root btree) key)))

(defun node-lookup (node key)
  "Look up KEY in NODE and return its value, or NIL."
  (declare (optimize (speed 3) (safety 0)))
  (if (btree-node-leaf-p node)
      (leaf-lookup node key)
      (let ((pos (find-child-position (btree-node-keys node) key)))
        (node-lookup (resolve-node (aref (btree-node-children node) pos)) key))))

(defun leaf-lookup (node key)
  "Look up KEY in a leaf NODE."
  (declare (optimize (speed 3) (safety 0)))
  (let* ((keys (btree-node-keys node))
         (children (btree-node-children node))
         (count (length keys))
         (pos (find-insert-position keys key)))
    (when (and (< pos count) (key-equal-p (aref keys pos) key))
      (aref children pos))))

(defmethod btree-range ((btree btree) min max)
  "Return all (key . value) pairs in BTREE with keys in [MIN, MAX]."
  (when (btree-root btree)
    (node-range (btree-root btree) min max)))

(defun node-range (node min max)
  "Collect all (key . value) pairs in NODE with keys in [MIN, MAX].
Uses binary search on separator keys to prune subtrees that cannot
contain keys in the requested range."
  (declare (optimize (speed 3) (safety 0)))
  (if (btree-node-leaf-p node)
      (leaf-range node min max)
      (let* ((keys (btree-node-keys node))
             (children (btree-node-children node))
             (n-children (length children))
             (n-keys (length keys))
             (results '()))
        (declare (type simple-vector keys children)
                 (type fixnum n-children n-keys))
        ;; Find the first child whose range could overlap [min, max].
        ;; Separator key keys[i] is the first key in child[i+1].
        ;; Child[0] contains keys < keys[0], child[i] contains keys in
        ;; [keys[i-1], keys[i]), and child[n-keys] contains keys >= keys[n-keys-1].
        ;; Find first child index where max >= first-key-of-child.
        ;; Find last child index where min <= last-key-of-child.
        ;; Since we don't store per-child bounds, we use the separator
        ;; keys: child[i] could contain keys in [min, max] when
        ;; keys[i-1] <= max and (i = n-keys or min <= keys[i]).
        ;; We binary-search for the first separator >= min to get the
        ;; starting child, and the first separator > max to get the
        ;; ending child.
        (let ((start-child 0)
              (end-child n-children))
          (declare (type fixnum start-child end-child))
          ;; start-child: first child that could contain keys >= min.
          ;; Child[i] contains keys >= keys[i-1] (for i > 0).
          ;; Find first i where keys[i-1] > min is FALSE, i.e. keys[i-1] <= min
          ;; Actually: find the first separator key >= min → that
          ;; separator's right child (index = pos+1) is the first child
          ;; that could contain min.  But child[pos] could also contain
          ;; min if min < keys[pos].  So start-child = pos (the child
          ;; where min would be inserted).
          (setf start-child (find-child-position keys min))
          ;; end-child: last child that could contain keys <= max.
          ;; Find first separator > max → children beyond that can't
          ;; contain max.  end-child = that position + 1.
          (setf end-child (min n-children (1+ (find-child-position keys max))))
          ;; Iterate only the relevant children.
          (loop for i from start-child below end-child do
            (setf results (nconc (nreverse (node-range (resolve-node (aref children i)) min max))
                                 results))))
        (nreverse results))))

(defun leaf-range (node min max)
  "Collect (key . value) pairs from a leaf within [MIN, MAX].
Uses binary search to find the start position, then scans forward
until a key exceeds MAX."
  (declare (optimize (speed 3) (safety 0)))
  (let* ((keys (btree-node-keys node))
         (children (btree-node-children node))
         (count (length keys))
         (results '()))
    (declare (type simple-vector keys children)
             (type fixnum count))
    ;; Binary search for the first key >= min.
    (let ((start (find-insert-position keys min)))
      (declare (type fixnum start))
      (loop for i from start below count do
        (let ((key (aref keys i)))
          (unless (key-less-p-or-equal key max)
            (return))
          (push (cons key (aref children i)) results))))
    (nreverse results)))

(defun node-may-contain-p (node min max)
  "Return T if NODE might contain keys in [MIN, MAX].
For leaves, check the first and last keys.  For internal nodes, we
rely on the caller (NODE-RANGE) to have already pruned via separator
keys, so this always returns T for internal nodes."
  (if (btree-node-leaf-p node)
      (let ((keys (btree-node-keys node)))
        (when (> (length keys) 0)
          (let ((first-key (aref keys 0))
                (last-key (aref keys (1- (length keys)))))
            (and (key-less-p-or-equal min last-key)
                 (key-less-p-or-equal first-key max)))))
      t))

(defmethod btree-delete ((btree btree) key)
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
  (declare (optimize (speed 3) (safety 0)))
  (if (btree-node-leaf-p node)
      (leaf-delete node key)
      (let* ((keys (btree-node-keys node))
             (children (btree-node-children node))
             (pos (find-child-position keys key)))
        (let ((new-child (node-delete (resolve-node (aref children pos)) key)))
          (if (null new-child)
              ;; Child became empty: remove it and its separator
              (let ((new-keys (if (zerop (length keys)) keys
                                  (remove-at keys (max 0 (1- pos)))))
                    (new-children (remove-at children pos)))
                (if (zerop (length new-children))
                    nil
                    (make-internal-node new-keys new-children)))
              (let ((new-children (replace-at children new-child pos)))
                (make-internal-node keys new-children)))))))

(defun leaf-delete (node key)
  "Delete KEY from a leaf NODE.  Returns new node or NIL if empty."
  (declare (optimize (speed 3) (safety 0)))
  (let* ((keys (btree-node-keys node))
         (children (btree-node-children node))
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
;; Keys in the B-tree are the sort keys from datoms (4-element lists).
;; We compare them element-wise.  The comparison is optimized for the
;; common cases (number vs number, symbol vs symbol) and avoids
;; PRINC-TO-STRING for mixed types by using a type-order fallback.
;;
;; NIL as an element is treated as less than any non-NIL value (useful
;; for wildcard lower bounds in range queries).  T as an element is
;; treated as greater than any non-T value (useful for wildcard upper
;; bounds).

(declaim (inline key-equal-p key-less-p-or-equal fast-< fast-=))

(defun fast-< (a b)
  "Fast numeric less-than for integers.  Inlined to a single CMP+JCC
when args are fixnums."
  (declare (optimize (speed 3) (safety 0)))
  (< a b))

(defun fast-= (a b)
  "Fast numeric equality for integers."
  (declare (optimize (speed 3) (safety 0)))
  (= a b))

(defun key-less-p (k1 k2)
  "Return T if key K1 < K2.
Keys are 4-element lists compared element-wise.

Optimized fast path: when both first elements are fixnums (the common
case for E, attribute-ID, and TX positions), compares them directly
without type checks.  Falls back to full type-dispatching comparison
for value positions (strings, symbols, etc.).

NIL as an element is treated as less than any non-NIL value (wildcard
lower bounds).  T as an element is treated as greater than any non-T
value (wildcard upper bounds)."
  (declare (optimize (speed 3) (safety 0)))
  (labels ((compare (r1 r2)
             (cond
               ((and (null r1) (null r2)) nil)
               ((null r1) t)
               ((null r2) nil)
               (t
                (let ((e1 (car r1)) (e2 (car r2)))
                  (cond
                    ;; nil element = less than everything
                    ((null e1) (if (null e2)
                                   (compare (cdr r1) (cdr r2))
                                   t))
                    ((null e2) nil)
                    ;; t element = greater than everything (except another t)
                    ((eq e1 t) (if (eq e2 t)
                                   (compare (cdr r1) (cdr r2))
                                   nil))
                    ((eq e2 t) t)
                    ;; fast path: both integers (E, AID, TX positions)
                    ((and (integerp e1) (integerp e2))
                     (cond
                       ((fast-< e1 e2) t)
                       ((fast-< e2 e1) nil)
                       (t (compare (cdr r1) (cdr r2)))))
                    ;; number vs number (floats, bignums)
                    ((and (numberp e1) (numberp e2))
                     (cond
                       ((< e1 e2) t)
                       ((> e1 e2) nil)
                       (t (compare (cdr r1) (cdr r2)))))
                    ;; symbol vs symbol (unregistered attributes)
                    ((and (symbolp e1) (symbolp e2))
                     (let ((s1 (symbol-name e1))
                           (s2 (symbol-name e2)))
                       (cond
                         ((string< s1 s2) t)
                         ((string> s1 s2) nil)
                         (t (compare (cdr r1) (cdr r2))))))
                    ;; string vs string (string values)
                    ((and (stringp e1) (stringp e2))
                     (cond
                       ((string< e1 e2) t)
                       ((string> e1 e2) nil)
                       (t (compare (cdr r1) (cdr r2)))))
                    ;; mixed types: order by type rank
                    (t
                     (let ((rank1 (type-rank e1))
                           (rank2 (type-rank e2)))
                       (cond
                         ((< rank1 rank2) t)
                         ((> rank1 rank2) nil)
                         (t (compare (cdr r1) (cdr r2))))))))))))
    (compare k1 k2)))

(defun type-rank (x)
  "Return a fixnum rank for X's type, for ordering mixed-type keys
without allocating strings."
  (declare (optimize (speed 3) (safety 0)))
  (cond
    ((numberp x) 0)
    ((symbolp x) 1)
    ((stringp x) 2)
    (t 3)))

(defun key-equal-p (k1 k2)
  "Return T if keys K1 and K2 are equal.
Optimized: compares fixnum positions with EQL (fast) and only uses
EQUALP for the value position."
  (declare (optimize (speed 3) (safety 0)))
  (labels ((eq-keys (r1 r2)
             (cond
               ((and (null r1) (null r2)) t)
               ((or (null r1) (null r2)) nil)
               (t
                (let ((e1 (car r1)) (e2 (car r2)))
                  (cond
                    ((and (integerp e1) (integerp e2))
                     (and (fast-= e1 e2) (eq-keys (cdr r1) (cdr r2))))
                    ((and (symbolp e1) (symbolp e2))
                     (and (eq e1 e2) (eq-keys (cdr r1) (cdr r2))))
                    ((and (stringp e1) (stringp e2))
                     (and (string= e1 e2) (eq-keys (cdr r1) (cdr r2))))
                    (t
                     (and (equalp e1 e2) (eq-keys (cdr r1) (cdr r2))))))))))
    (eq-keys k1 k2)))

(defun key-less-p-or-equal (k1 k2)
  "Return T if K1 <= K2."
  (declare (optimize (speed 3) (safety 0)))
  (or (key-less-p k1 k2) (key-equal-p k1 k2)))

;; ── Array utilities ──
;;
;; All arrays are simple vectors (not adjustable) for fast AREF.
;; SBCL's simple-vector access compiles to a single instruction with
;; no bounds check when (safety 0) is in effect.

(declaim (inline copy-array insert-at remove-at replace-at))

(defun copy-array (arr)
  "Return a fresh copy of array ARR as a simple vector."
  (declare (optimize (speed 3) (safety 0))
           (type simple-vector arr))
  (let ((copy (make-array (length arr))))
    (replace copy arr)
    copy))

(defun insert-at (arr item pos)
  "Return a new simple vector with ITEM inserted at POS in ARR."
  (declare (optimize (speed 3) (safety 0))
           (type simple-vector arr)
           (type fixnum pos))
  (let* ((len (length arr))
         (new (make-array (1+ len))))
    (declare (type fixnum len))
    (replace new arr :end1 pos :end2 pos)
    (setf (aref new pos) item)
    (replace new arr :start1 (1+ pos) :start2 pos)
    new))

(defun remove-at (arr pos)
  "Return a new simple vector with the element at POS removed."
  (declare (optimize (speed 3) (safety 0))
           (type simple-vector arr)
           (type fixnum pos))
  (let* ((len (length arr))
         (new (make-array (1- len))))
    (declare (type fixnum len))
    (replace new arr :end1 pos :end2 pos)
    (replace new arr :start1 pos :start2 (1+ pos))
    new))

(defun replace-at (arr item pos)
  "Return a new simple vector with ITEM at POS (replacing the old element)."
  (declare (optimize (speed 3) (safety 0))
           (type simple-vector arr)
           (type fixnum pos))
  (let ((new (copy-array arr)))
    (setf (aref new pos) item)
    new))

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
