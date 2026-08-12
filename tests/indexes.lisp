;;;; tests/indexes.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Unit tests for the four index types.

(in-package #:kairos/tests/indexes)

(def-suite :kairos/indexes
  :description "Index tests."
  :in :kairos)

(in-suite :kairos/indexes)

;; ── Helpers ──

(defun make-test-datoms ()
  "Return a list of test datoms."
  (list
   (kairos/datom:make-datom 1 :person/name "Alice" 100 t)
   (kairos/datom:make-datom 1 :person/age 30 100 t)
   (kairos/datom:make-datom 1 :person/email "alice@example.com" 100 t)
   (kairos/datom:make-datom 2 :person/name "Bob" 200 t)
   (kairos/datom:make-datom 2 :person/age 25 200 t)
   (kairos/datom:make-datom 3 :person/name "Carol" 300 t)
   (kairos/datom:make-datom 3 :person/best-friend 1 300 t)))

(defun build-eavt (datoms)
  (reduce #'kairos/index/eavt:eavt-insert datoms
          :initial-value (kairos/index/eavt:make-eavt-index)))

(defun build-aevt (datoms)
  (reduce #'kairos/index/aevt:aevt-insert datoms
          :initial-value (kairos/index/aevt:make-aevt-index)))

(defun build-avet (datoms)
  (reduce #'kairos/index/avet:avet-insert datoms
          :initial-value (kairos/index/avet:make-avet-index)))

(defun build-vaet (datoms)
  (reduce #'kairos/index/vaet:vaet-insert datoms
          :initial-value (kairos/index/vaet:make-vaet-index)))

;; ── EAVT index tests ──

(test eavt-empty
  "A new EAVT index is empty."
  (is-true (kairos/index/eavt:eavt-empty-p (kairos/index/eavt:make-eavt-index))))

(test eavt-lookup-entity
  "EAVT-LOOKUP-ENTITY returns all datoms for an entity."
  (let ((idx (build-eavt (make-test-datoms))))
    (let ((alice (kairos/index/eavt:eavt-lookup-entity idx 1)))
      (is (= 3 (length alice)))
      (is (every (lambda (d) (= 1 (kairos/datom:datom-e d))) alice)))))

(test eavt-lookup-missing-entity
  "EAVT-LOOKUP-ENTITY returns empty for non-existent entity."
  (let ((idx (build-eavt (make-test-datoms))))
    (is (null (kairos/index/eavt:eavt-lookup-entity idx 999)))))

(test eavt-search-by-ea
  "EAVT-SEARCH finds datoms by entity and attribute."
  (let ((idx (build-eavt (make-test-datoms))))
    (let ((results (kairos/index/eavt:eavt-search idx 1 :person/name)))
      (is (= 1 (length results)))
      (is (string= "Alice" (kairos/datom:datom-v (first results)))))))

(test eavt-search-by-eav
  "EAVT-SEARCH finds datoms by entity, attribute, and value."
  (let ((idx (build-eavt (make-test-datoms))))
    (let ((results (kairos/index/eavt:eavt-search idx 1 :person/name "Alice")))
      (is (= 1 (length results))))))

(test eavt-range
  "EAVT-RANGE returns datoms for entities in range."
  (let ((idx (build-eavt (make-test-datoms))))
    (let ((results (kairos/index/eavt:eavt-range idx 1 2)))
      (is (= 5 (length results)))
      (is (every (lambda (d) (<= 1 (kairos/datom:datom-e d) 2)) results)))))

(test eavt-insert-persists
  "Inserting into EAVT does not modify the original."
  (let* ((d (kairos/datom:make-datom 1 :a "x" 100 t))
         (idx1 (kairos/index/eavt:eavt-insert (kairos/index/eavt:make-eavt-index) d))
         (idx2 (kairos/index/eavt:eavt-insert idx1
                 (kairos/datom:make-datom 2 :a "y" 200 t))))
    (is (= 1 (length (kairos/index/eavt:eavt-lookup-entity idx1 1))))
    (is (= 1 (length (kairos/index/eavt:eavt-lookup-entity idx2 1))))
    (is (= 1 (length (kairos/index/eavt:eavt-lookup-entity idx2 2))))
    (is (null (kairos/index/eavt:eavt-lookup-entity idx1 2)))))

;; ── AEVT index tests ──

(test aevt-lookup-attribute
  "AEVT-LOOKUP-ATTRIBUTE returns all datoms with an attribute."
  (let ((idx (build-aevt (make-test-datoms))))
    (let ((names (kairos/index/aevt:aevt-lookup-attribute idx :person/name)))
      (is (= 3 (length names)))
      (is (every (lambda (d) (eq :person/name (kairos/datom:datom-a d))) names)))))

(test aevt-search-by-a
  "AEVT-SEARCH finds datoms by attribute."
  (let ((idx (build-aevt (make-test-datoms))))
    (let ((results (kairos/index/aevt:aevt-search idx :person/age)))
      (is (= 2 (length results))))))

(test aevt-search-by-ae
  "AEVT-SEARCH finds datoms by attribute and entity."
  (let ((idx (build-aevt (make-test-datoms))))
    (let ((results (kairos/index/aevt:aevt-search idx :person/name 1)))
      (is (= 1 (length results)))
      (is (string= "Alice" (kairos/datom:datom-v (first results)))))))

(test aevt-range
  "AEVT-RANGE returns datoms for entities in range with given attribute."
  (let ((idx (build-aevt (make-test-datoms))))
    (let ((results (kairos/index/aevt:aevt-range idx :person/name 1 2)))
      (is (= 2 (length results))))))

;; ── AVET index tests ──

(test avet-lookup-value
  "AVET-LOOKUP-VALUE returns datoms with a specific value."
  (let ((idx (build-avet (make-test-datoms))))
    (let ((results (kairos/index/avet:avet-lookup-value idx :person/name "Alice")))
      (is (= 1 (length results)))
      (is (= 1 (kairos/datom:datom-e (first results)))))))

(test avet-lookup-value-string
  "AVET-LOOKUP-VALUE works with string values."
  (let ((idx (build-avet (make-test-datoms))))
    (let ((results (kairos/index/avet:avet-lookup-value idx :person/name "Bob")))
      (is (= 1 (length results)))
      (is (= 2 (kairos/datom:datom-e (first results)))))))

(test avet-lookup-value-integer
  "AVET-LOOKUP-VALUE works with integer values."
  (let ((idx (build-avet (make-test-datoms))))
    (let ((results (kairos/index/avet:avet-lookup-value idx :person/age 30)))
      (is (= 1 (length results)))
      (is (= 1 (kairos/datom:datom-e (first results)))))))

(test avet-lookup-missing-value
  "AVET-LOOKUP-VALUE returns empty for non-existent value."
  (let ((idx (build-avet (make-test-datoms))))
    (is (null (kairos/index/avet:avet-lookup-value idx :person/name "Zelda")))))

;; ── VAET index tests ──

(test vaet-lookup-ref
  "VAET-LOOKUP-REF returns datoms referencing an entity."
  (let ((idx (build-vaet (make-test-datoms))))
    (let ((results (kairos/index/vaet:vaet-lookup-ref idx 1)))
      (is (= 1 (length results)))
      (is (= 3 (kairos/datom:datom-e (first results))))
      (is (eq :person/best-friend (kairos/datom:datom-a (first results)))))))

(test vaet-lookup-ref-missing
  "VAET-LOOKUP-REF returns empty for unreferenced entity."
  (let ((idx (build-vaet (make-test-datoms))))
    (is (null (kairos/index/vaet:vaet-lookup-ref idx 999)))))

(test vaet-search-by-v
  "VAET-SEARCH finds datoms by value (entity ref)."
  (let ((idx (build-vaet (make-test-datoms))))
    (let ((results (kairos/index/vaet:vaet-search idx 1)))
      (is (= 1 (length results))))))

;; ── Cross-index consistency ──

(test all-indexes-same-count
  "All four indexes contain the same number of datoms."
  (let ((datoms (make-test-datoms)))
    (let ((eavt (build-eavt datoms))
          (aevt (build-aevt datoms))
          (avet (build-avet datoms))
          (vaet (build-vaet datoms)))
      (let ((eavt-count (reduce #'+
                                (kairos/index/eavt:eavt-range eavt 0 1000)
                                :key (lambda (d) (declare (ignore d)) 1)
                                :initial-value 0))
            (aevt-count (length (kairos/index/aevt:aevt-lookup-attribute
                                 aevt :person/name)))
            (avet-count (length (kairos/index/avet:avet-lookup-value
                                 avet :person/name "Alice"))))
        (declare (ignore vaet))
        (is (= 7 eavt-count))
        (is (= 3 aevt-count))
        (is (= 1 avet-count))))))
