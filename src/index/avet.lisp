;;;; src/index/avet.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; AVET index: datoms sorted by Attribute, Value, Entity, Tx.

(in-package #:kairos/index/avet)

(defclass avet-index ()
  ((tree :reader avet-tree :initarg :tree :initform nil
         :documentation "Persistent B-tree keyed by AVET sort order."))
  (:documentation
   "The AVET index: datoms sorted by Attribute, Value, Entity, Tx.

Supports 'which entities have this value for this attribute' queries
- the lookup pattern for unique attributes and reverse references.
AVET-LOOKUP-VALUE returns all entities whose given attribute equals a
specific value.

Only attributes declared as :indexed in the schema are included in
the AVET index."))

(defun make-avet-index ()
  "Create a new empty AVET-INDEX."
  (make-instance 'avet-index
                 :tree (kairos/storage/btree:make-btree :key-order :avet)))

(defun avet-empty-p (index)
  "Return T if INDEX contains no datoms."
  (or (null (avet-tree index))
      (kairos/storage/btree:btree-empty-p (avet-tree index))))

(defun avet-insert (index datom)
  "Insert DATOM into INDEX and return a new AVET-INDEX."
  (let* ((key (kairos/datom:datom-key datom :avet))
         (new-tree (kairos/storage/btree:btree-insert
                    (avet-tree index) key datom)))
    (make-instance 'avet-index :tree new-tree)))

(defun avet-bulk-insert (index datoms)
  "Insert DATOMS (a list) into INDEX and return a new AVET-INDEX.
More efficient than repeated AVET-INSERT because it sorts once and
uses the B-tree's bulk-insert path."
  (let ((pairs (mapcar (lambda (d)
                         (cons (kairos/datom:datom-key d :avet) d))
                       datoms)))
    (let ((new-tree (kairos/storage/btree:btree-bulk-insert
                     (avet-tree index) pairs)))
      (make-instance 'avet-index :tree new-tree))))

(defun avet-search (index a v &optional e)
  "Search INDEX for datoms matching attribute A and value V, and
optionally entity E.  Returns a list of matching datoms."
  (let* ((tree (avet-tree index))
         (aid (kairos/datom:attr-id-or-self a))
         (min-key (if e
                      (list aid v e nil)
                      (list aid v nil nil)))
         (max-key (if e
                      (list aid v e t)
                      (list aid v t t)))
         (pairs (kairos/storage/btree:btree-range tree min-key max-key)))
    (mapcar #'cdr pairs)))

(defun avet-range (index a v-min v-max)
  "Return all datoms in INDEX with attribute A and values in
[V-MIN, V-MAX]."
  (let* ((tree (avet-tree index))
         (aid (kairos/datom:attr-id-or-self a))
         (min-key (list aid v-min nil nil))
         (max-key (list aid v-max t t))
         (pairs (kairos/storage/btree:btree-range tree min-key max-key)))
    (mapcar #'cdr pairs)))

(defun avet-lookup-value (index attribute value)
  "Return all datoms in INDEX whose ATTRIBUTE equals VALUE.
For unique attributes this returns at most one datom."
  (let* ((tree (avet-tree index))
         (aid (kairos/datom:attr-id-or-self attribute))
         (min-key (list aid value nil nil))
         (max-key (list aid value t t))
         (pairs (kairos/storage/btree:btree-range tree min-key max-key)))
    (mapcar #'cdr pairs)))

(defun avet-remove (index datom)
  "Remove DATOM from INDEX and return a new AVET-INDEX.
Used for retractions."
  (let* ((key (kairos/datom:datom-key datom :avet))
         (new-tree (kairos/storage/btree:btree-delete
                    (avet-tree index) key)))
    (make-instance 'avet-index :tree new-tree)))
