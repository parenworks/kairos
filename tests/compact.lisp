;;;; tests/compact.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Tests for compact datom representation and batch storage.

(in-package #:kairos/tests/compact)

(def-suite :kairos/compact
  :description "Compact datom representation tests."
  :in :kairos)

(in-suite :kairos/compact)

(test pack-unpack-datom-string
  "Pack and unpack a datom with a string value."
  (let* ((d (make-datom 42 :person/name "Alice" 10))
         (packed (pack-datom d))
         (unpacked (unpack-datom packed)))
    (is (= 42 (datom-e unpacked)))
    (is (eq :person/name (datom-a unpacked)))
    (is (string= "Alice" (datom-v unpacked)))
    (is (= 10 (datom-tx unpacked)))
    (is-true (datom-added-p unpacked))))

(test pack-unpack-datom-integer
  "Pack and unpack a datom with an integer value."
  (let* ((d (make-datom 1 :person/age 30 5))
         (packed (pack-datom d))
         (unpacked (unpack-datom packed)))
    (is (= 30 (datom-v unpacked)))))

(test pack-unpack-datom-retraction
  "Pack and unpack a retraction datom."
  (let* ((d (make-datom 1 :person/name "Alice" 5 nil))
         (packed (pack-datom d))
         (unpacked (unpack-datom packed)))
    (is-false (datom-added-p unpacked))))

(test pack-unpack-datom-ref
  "Pack and unpack a datom with a ref value."
  (let* ((d (make-datom 1 :person/employer 100 3))
         (packed (pack-datom d))
         (unpacked (unpack-datom packed)))
    (is (= 100 (datom-v unpacked)))))

(test pack-unpack-datom-nil-value
  "Pack and unpack a datom with a nil value."
  (let* ((d (make-datom 1 :person/nickname nil 3))
         (packed (pack-datom d))
         (unpacked (unpack-datom packed)))
    (is (null (datom-v unpacked)))))

(test pack-datom-is-compact
  "Packed datom is smaller than the struct representation."
  (let* ((d (make-datom 1 :a "x" 0))
         (packed (pack-datom d)))
    ;; Packed should be a byte vector
    (is (typep packed '(vector (unsigned-byte 8))))
    ;; Should be reasonably small (e < 8 + attr-len(4) + 1(:a) + tag(1) +
    ;; str-len(4) + 1("x") + tx(8) + added(1) = 28 bytes)
    (is (<= (length packed) 64))))

;; ── Datom array tests ──

(test datom-array-basic
  "Datom array push and get."
  (let ((arr (make-datom-array 4)))
    (is (= 0 (datom-array-length arr)))
    (datom-array-push arr (make-datom 1 :a "x"))
    (datom-array-push arr (make-datom 2 :a "y"))
    (is (= 2 (datom-array-length arr)))
    (is (= 1 (datom-e (datom-array-get arr 0))))
    (is (= 2 (datom-e (datom-array-get arr 1))))))

(test datom-array-grows
  "Datom array grows beyond initial size."
  (let ((arr (make-datom-array 2)))
    (dotimes (i 10)
      (datom-array-push arr (make-datom i :a "x")))
    (is (= 10 (datom-array-length arr)))
    (is (= 5 (datom-e (datom-array-get arr 5))))))

(test datom-array-sort
  "Datom array sort orders by key function."
  (let ((arr (make-datom-array 3)))
    (datom-array-push arr (make-datom 3 :a "c"))
    (datom-array-push arr (make-datom 1 :a "a"))
    (datom-array-push arr (make-datom 2 :a "b"))
    (let ((sorted (datom-array-sort arr #'eavt-key)))
      (is (= 1 (datom-e (datom-array-get sorted 0))))
      (is (= 2 (datom-e (datom-array-get sorted 1))))
      (is (= 3 (datom-e (datom-array-get sorted 2)))))))

;; ── Batch packing tests ──

(test pack-unpack-batch
  "Pack and unpack a batch of datoms."
  (let* ((datoms (list (make-datom 1 :person/name "Alice" 10)
                       (make-datom 2 :person/name "Bob" 11)
                       (make-datom 3 :person/age 30 12)))
         (packed (pack-datom-batch datoms))
         (unpacked (unpack-datom-batch packed)))
    (is (= 3 (length unpacked)))
    (is (= 1 (datom-e (first unpacked))))
    (is (string= "Alice" (datom-v (first unpacked))))
    (is (= 3 (datom-e (third unpacked))))
    (is (= 30 (datom-v (third unpacked))))))

(test pack-unpack-batch-empty
  "Pack and unpack an empty batch."
  (let* ((packed (pack-datom-batch '()))
         (unpacked (unpack-datom-batch packed)))
    (is (null unpacked))))

(test pack-unpack-batch-retractions
  "Pack and unpack a batch with retractions."
  (let* ((datoms (list (make-datom 1 :a "x" 5 t)
                       (make-datom 1 :a "x" 6 nil)))
         (packed (pack-datom-batch datoms))
         (unpacked (unpack-datom-batch packed)))
    (is (= 2 (length unpacked)))
    (is-true (datom-added-p (first unpacked)))
    (is-false (datom-added-p (second unpacked)))))

(test datom-array-to-packed-roundtrip
  "Datom array to packed and back preserves data."
  (let ((arr (make-datom-array 3)))
    (datom-array-push arr (make-datom 1 :a "x" 10))
    (datom-array-push arr (make-datom 2 :a "y" 11))
    (let* ((packed (datom-array-to-packed arr))
           (restored (datom-array-from-packed packed)))
      (is (= 2 (datom-array-length restored)))
      (is (= 1 (datom-e (datom-array-get restored 0))))
      (is (string= "x" (datom-v (datom-array-get restored 0))))
      (is (= 2 (datom-e (datom-array-get restored 1)))))))
