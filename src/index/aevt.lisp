;;;; src/index/aevt.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; AEVT index: datoms sorted by Attribute, Entity, Value, Tx.

(in-package #:kairos/index/aevt)

(defclass aevt-index ()
  ((tree :reader aevt-tree :initarg :tree :initform nil
         :documentation "Persistent B-tree keyed by AEVT sort order."))
  (:documentation
   "The AEVT index: datoms sorted by Attribute, Entity, Value, Tx.

Serves 'for this attribute, which entities have values' queries.
AEVT-LOOKUP-ATTRIBUTE returns all datoms with a given attribute name.
This is the workhorse for Datalog clauses of the form
(?e :attribute ?v)."))

(defun make-aevt-index ()
  "Create a new empty AEVT-INDEX."
  (make-instance 'aevt-index
                 :tree (kairos/storage/btree:make-btree :key-order :aevt)))

(defun aevt-empty-p (index)
  "Return T if INDEX contains no datoms."
  (or (null (aevt-tree index))
      (kairos/storage/btree:btree-empty-p (aevt-tree index))))

(defun aevt-insert (index datom)
  "Insert DATOM into INDEX and return a new AEVT-INDEX."
  (let* ((key (kairos/datom:datom-key datom :aevt))
         (new-tree (kairos/storage/btree:btree-insert
                    (aevt-tree index) key datom)))
    (make-instance 'aevt-index :tree new-tree)))

(defun aevt-bulk-insert (index datoms)
  "Insert DATOMS (a list) into INDEX and return a new AEVT-INDEX.
More efficient than repeated AEVT-INSERT because it sorts once and
uses the B-tree's bulk-insert path."
  (let ((pairs (mapcar (lambda (d)
                         (cons (kairos/datom:datom-key d :aevt) d))
                       datoms)))
    (let ((new-tree (kairos/storage/btree:btree-bulk-insert
                     (aevt-tree index) pairs)))
      (make-instance 'aevt-index :tree new-tree))))

(defun aevt-search (index a &optional e v)
  "Search INDEX for datoms matching attribute A, and optionally
entity E and value V.  Returns a list of matching datoms."
  (let* ((tree (aevt-tree index))
         (min-key (if e
                      (if v
                          (list a e v nil)
                          (list a e nil nil))
                      (list a nil nil nil)))
         (max-key (if e
                      (if v
                          (list a e v t)
                          (list a e t t))
                      (list a t t t)))
         (pairs (kairos/storage/btree:btree-range tree min-key max-key)))
    (mapcar #'cdr pairs)))

(defun aevt-range (index a e-min e-max)
  "Return all datoms in INDEX with attribute A and entity ids in
[E-MIN, E-MAX]."
  (let* ((tree (aevt-tree index))
         (min-key (list a e-min nil nil))
         (max-key (list a e-max t t))
         (pairs (kairos/storage/btree:btree-range tree min-key max-key)))
    (mapcar #'cdr pairs)))

(defun aevt-lookup-attribute (index attribute)
  "Return all datoms in INDEX with the given ATTRIBUTE name."
  (let* ((tree (aevt-tree index))
         (min-key (list attribute nil nil nil))
         (max-key (list attribute t t t))
         (pairs (kairos/storage/btree:btree-range tree min-key max-key)))
    (mapcar #'cdr pairs)))

(defun aevt-remove (index datom)
  "Remove DATOM from INDEX and return a new AEVT-INDEX.
Used for retractions."
  (let* ((key (kairos/datom:datom-key datom :aevt))
         (new-tree (kairos/storage/btree:btree-delete
                    (aevt-tree index) key)))
    (make-instance 'aevt-index :tree new-tree)))
