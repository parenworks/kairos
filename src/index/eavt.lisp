;;;; src/index/eavt.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; EAVT index: datoms sorted by Entity, Attribute, Value, Tx.

(in-package #:kairos/index/eavt)

(defclass eavt-index ()
  ((tree :reader eavt-tree :initarg :tree :initform nil
         :documentation "Persistent B-tree keyed by EAVT sort order."))
  (:documentation
   "The EAVT index: datoms sorted by Entity, Attribute, Value, Tx.

This is the primary index for 'give me everything about this entity'
queries.  EAVT-LOOKUP-ENTITY returns all datoms for a given entity id.
EAVT-RANGE supports range scans over entity ids."))

(defun make-eavt-index ()
  "Create a new empty EAVT-INDEX."
  (make-instance 'eavt-index
                 :tree (kairos/storage/btree:make-btree :key-order :eavt)))

(defun eavt-empty-p (index)
  "Return T if INDEX contains no datoms."
  (or (null (eavt-tree index))
      (kairos/storage/btree:btree-empty-p (eavt-tree index))))

(defun eavt-insert (index datom)
  "Insert DATOM into INDEX and return a new EAVT-INDEX.
The original index is unchanged."
  (let* ((key (kairos/datom:datom-key datom :eavt))
         (new-tree (kairos/storage/btree:btree-insert
                    (eavt-tree index) key datom)))
    (make-instance 'eavt-index :tree new-tree)))

(defun eavt-bulk-insert (index datoms)
  "Insert DATOMS (a list) into INDEX and return a new EAVT-INDEX.
More efficient than repeated EAVT-INSERT because it sorts once and
uses the B-tree's bulk-insert path."
  (let ((pairs (mapcar (lambda (d)
                         (cons (kairos/datom:datom-key d :eavt) d))
                       datoms)))
    (let ((new-tree (kairos/storage/btree:btree-bulk-insert
                     (eavt-tree index) pairs)))
      (make-instance 'eavt-index :tree new-tree))))

(defun eavt-search (index e a &optional v)
  "Search INDEX for datoms matching entity E and attribute A, and
optionally value V.  Returns a list of matching datoms."
  (let* ((tree (eavt-tree index))
         (aid (kairos/datom:attr-id-or-self a))
         (min-key (if v
                      (list e aid v nil)
                      (list e aid nil nil)))
         (max-key (if v
                      (list e aid v t)
                      (list e aid t t)))
         (pairs (kairos/storage/btree:btree-range tree min-key max-key)))
    (mapcar #'cdr pairs)))

(defun eavt-range (index e-min e-max)
  "Return all datoms in INDEX with entity ids in [E-MIN, E-MAX]."
  (let* ((tree (eavt-tree index))
         (min-key (list e-min nil nil nil))
         (max-key (list e-max t t t))
         (pairs (kairos/storage/btree:btree-range tree min-key max-key)))
    (mapcar #'cdr pairs)))

(defun eavt-lookup-entity (index entity-id)
  "Return all datoms for ENTITY-ID in INDEX.
This is the primary use of the EAVT index: fetching the full state of
an entity."
  (let* ((tree (eavt-tree index))
         (min-key (list entity-id nil nil nil))
         (max-key (list entity-id t t t))
         (pairs (kairos/storage/btree:btree-range tree min-key max-key)))
    (mapcar #'cdr pairs)))

(defun eavt-remove (index datom)
  "Remove DATOM from INDEX and return a new EAVT-INDEX.
The original index is unchanged.  Used for retractions."
  (let* ((key (kairos/datom:datom-key datom :eavt))
         (new-tree (kairos/storage/btree:btree-delete
                    (eavt-tree index) key)))
    (make-instance 'eavt-index :tree new-tree)))
