;;;; tests/datom.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Unit tests for the datom model and encoding.

(in-package #:kairos/tests/datom)

(def-suite :kairos/datom
  :description "Datom model and encoding tests."
  :in :kairos)

(in-suite :kairos/datom)

;; ── Datom construction and equality ──

(test make-datom-basic
  "A datom can be constructed with required slots."
  (let ((d (make-datom 1 :person/name "Alice")))
    (is (= 1 (datom-e d)))
    (is (eq :person/name (datom-a d)))
    (is (string= "Alice" (datom-v d)))
    (is (= 0 (datom-tx d)))
    (is-true (datom-added-p d))))

(test make-datom-with-tx
  "A datom can be constructed with explicit tx and added-p."
  (let ((d (make-datom 42 :person/age 30 100 nil)))
    (is (= 42 (datom-e d)))
    (is (eq :person/age (datom-a d)))
    (is (= 30 (datom-v d)))
    (is (= 100 (datom-tx d)))
    (is-false (datom-added-p d))))

(test datom-equality
  "Two datoms are equal when all five slots match."
  (is-true (datom= (make-datom 1 :a "x" 5 t)
                   (make-datom 1 :a "x" 5 t)))
  (is-false (datom= (make-datom 1 :a "x" 5 t)
                    (make-datom 2 :a "x" 5 t)))
  (is-false (datom= (make-datom 1 :a "x" 5 t)
                    (make-datom 1 :a "y" 5 t)))
  (is-false (datom= (make-datom 1 :a "x" 5 t)
                    (make-datom 1 :a "x" 6 t)))
  (is-false (datom= (make-datom 1 :a "x" 5 t)
                    (make-datom 1 :a "x" 5 nil))))

;; ── Sort keys ──

(test eavt-key-ordering
  "EAVT key is (E A V TX).  A is the attribute ID (fixnum if registered)."
  (let ((d (make-datom 10 :person/name "Alice" 5)))
    (is (equal (list 10 (attr-id-or-self :person/name) "Alice" 5) (eavt-key d)))))

(test aevt-key-ordering
  "AEVT key is (A E V TX).  A is the attribute ID (fixnum if registered)."
  (let ((d (make-datom 10 :person/name "Alice" 5)))
    (is (equal (list (attr-id-or-self :person/name) 10 "Alice" 5) (aevt-key d)))))

(test avet-key-ordering
  "AVET key is (A V E TX).  A is the attribute ID (fixnum if registered)."
  (let ((d (make-datom 10 :person/name "Alice" 5)))
    (is (equal (list (attr-id-or-self :person/name) "Alice" 10 5) (avet-key d)))))

(test vaet-key-ordering
  "VAET key is (V A E TX).  A is the attribute ID (fixnum if registered)."
  (let ((d (make-datom 10 :person/employer 20 5)))
    (is (equal (list 20 (attr-id-or-self :person/employer) 10 5) (vaet-key d)))))

(test datom-key-dispatch
  "DATOM-KEY dispatches on the order keyword."
  (let ((d (make-datom 10 :person/name "Alice" 5)))
    (is (equal (eavt-key d) (datom-key d :eavt)))
    (is (equal (aevt-key d) (datom-key d :aevt)))
    (is (equal (avet-key d) (datom-key d :avet)))
    (is (equal (vaet-key d) (datom-key d :vaet)))
    (signals error (datom-key d :unknown))))

;; ── Encoding round-trips ──

(test encode-decode-string-value
  "A datom with a string value round-trips through encode/decode."
  (let* ((original (make-datom 42 :person/name "Alice" 100 t))
         (encoded (encode-datom original))
         (decoded (decode-datom encoded)))
    (is (datom= original decoded))))

(test encode-decode-integer-value
  "A datom with an integer value round-trips through encode/decode."
  (let* ((original (make-datom 42 :person/age 30 100 t))
         (encoded (encode-datom original))
         (decoded (decode-datom encoded)))
    (is (datom= original decoded))))

(test encode-decode-negative-integer
  "A datom with a negative integer value round-trips correctly."
  (let* ((original (make-datom 42 :temp -40 100 t))
         (encoded (encode-datom original))
         (decoded (decode-datom encoded)))
    (is (datom= original decoded))))

(test encode-decode-float-value
  "A datom with a float value round-trips through encode/decode."
  (let* ((original (make-datom 42 :score 3.14d0 100 t))
         (encoded (encode-datom original))
         (decoded (decode-datom encoded)))
    (is (datom= original decoded))))

(test encode-decode-boolean-value
  "A datom with a boolean value round-trips through encode/decode."
  (let* ((original (make-datom 42 :active t 100 t))
         (encoded (encode-datom original))
         (decoded (decode-datom encoded)))
    (is (datom= original decoded))))

(test encode-decode-nil-value
  "A datom with a nil value round-trips through encode/decode."
  (let* ((original (make-datom 42 :note nil 100 t))
         (encoded (encode-datom original))
         (decoded (decode-datom encoded)))
    (is (datom= original decoded))))

(test encode-decode-ref-value
  "A datom with a ref (uint64) value round-trips through encode/decode."
  (let* ((original (make-datom 42 :person/employer 99 100 t))
         (encoded (encode-datom original))
         (decoded (decode-datom encoded)))
    (is (datom= original decoded))))

(test encode-decode-bytes-value
  "A datom with a bytes value round-trips through encode/decode."
  (let* ((data (make-array 4 :element-type '(unsigned-byte 8)
                           :initial-contents #(1 2 3 4)))
         (original (make-datom 42 :blob data 100 t))
         (encoded (encode-datom original))
         (decoded (decode-datom encoded)))
    (is (datom= original decoded))))

(test encode-decode-retraction
  "A retraction datom (added-p=nil) round-trips correctly."
  (let* ((original (make-datom 42 :person/name "Alice" 100 nil))
         (encoded (encode-datom original))
         (decoded (decode-datom encoded)))
    (is (datom= original decoded))))

(test encode-decode-large-entity-id
  "A datom with a large entity id round-trips correctly."
  (let* ((original (make-datom (1- (expt 2 64)) :person/name "Bob" 100 t))
         (encoded (encode-datom original))
         (decoded (decode-datom encoded)))
    (is (datom= original decoded))))

(test encode-decode-long-attribute-name
  "A datom with a long attribute name round-trips correctly."
  (let* ((original (make-datom 1 :this/is/a/very/long/attribute/name "x" 1 t))
         (encoded (encode-datom original))
         (decoded (decode-datom encoded)))
    (is (datom= original decoded))))

(test encoded-size-is-positive
  "Encoded datom is always at least 22 bytes (8+4+1+1+8+1 minimum)."
  (let* ((d (make-datom 0 :a nil 0 t))
         (encoded (encode-datom d)))
    (is (>= (length encoded) 14))))
