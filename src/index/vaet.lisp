;;;; src/index/vaet.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; VAET index: datoms sorted by Value, Attribute, Entity, Tx.

(in-package #:kairos/index/vaet)

(defclass vaet-index ()
  ((tree :reader vaet-tree :initarg :tree :initform nil
         :documentation "Persistent B-tree keyed by VAET sort order."))
  (:documentation
   "The VAET index: datoms sorted by Value, Attribute, Entity, Tx.

This is the reverse index: 'who references this entity?'  It is built
only for attributes declared :db.type/ref in the schema.
VAET-LOOKUP-REF returns all datoms whose value is a given entity id,
enabling reverse navigation without scanning the EAVT index."))

(defun make-vaet-index ()
  "Create a new empty VAET-INDEX."
  (make-instance 'vaet-index
                 :tree (kairos/storage/btree:make-btree :key-order :vaet)))

(defun vaet-empty-p (index)
  "Return T if INDEX contains no datoms."
  (or (null (vaet-tree index))
      (kairos/storage/btree:btree-empty-p (vaet-tree index))))

(defun vaet-insert (index datom)
  "Insert DATOM into INDEX and return a new VAET-INDEX.
Only meaningful for :db.type/ref attributes."
  (let* ((key (kairos/datom:datom-key datom :vaet))
         (new-tree (kairos/storage/btree:btree-insert
                    (vaet-tree index) key datom)))
    (make-instance 'vaet-index :tree new-tree)))

(defun vaet-bulk-insert (index datoms)
  "Insert DATOMS (a list) into INDEX and return a new VAET-INDEX.
More efficient than repeated VAET-INSERT because it sorts once and
uses the B-tree's bulk-insert path."
  (let ((pairs (mapcar (lambda (d)
                         (cons (kairos/datom:datom-key d :vaet) d))
                       datoms)))
    (let ((new-tree (kairos/storage/btree:btree-bulk-insert
                     (vaet-tree index) pairs)))
      (make-instance 'vaet-index :tree new-tree))))

(defun vaet-search (index v &optional a e)
  "Search INDEX for datoms whose value (entity ref) is V, and
optionally matching attribute A and entity E."
  (let* ((tree (vaet-tree index))
         (aid (when a (kairos/datom:attr-id-or-self a)))
         (min-key (if a
                      (if e
                          (list v aid e nil)
                          (list v aid nil nil))
                      (list v nil nil nil)))
         (max-key (if a
                      (if e
                          (list v aid e t)
                          (list v aid t t))
                      (list v t t t)))
         (pairs (kairos/storage/btree:btree-range tree min-key max-key)))
    (mapcar #'cdr pairs)))

(defun vaet-range (index v-min v-max)
  "Return all datoms in INDEX with values (entity refs) in
[V-MIN, V-MAX]."
  (let* ((tree (vaet-tree index))
         (min-key (list v-min nil nil nil))
         (max-key (list v-max t t t))
         (pairs (kairos/storage/btree:btree-range tree min-key max-key)))
    (mapcar #'cdr pairs)))

(defun vaet-lookup-ref (index entity-id)
  "Return all datoms in INDEX whose value is ENTITY-ID.
This answers 'who references this entity?' without scanning EAVT."
  (let* ((tree (vaet-tree index))
         (min-key (list entity-id nil nil nil))
         (max-key (list entity-id t t t))
         (pairs (kairos/storage/btree:btree-range tree min-key max-key)))
    (mapcar #'cdr pairs)))

(defun vaet-remove (index datom)
  "Remove DATOM from INDEX and return a new VAET-INDEX.
Used for retractions."
  (let* ((key (kairos/datom:datom-key datom :vaet))
         (new-tree (kairos/storage/btree:btree-delete
                    (vaet-tree index) key)))
    (make-instance 'vaet-index :tree new-tree)))
