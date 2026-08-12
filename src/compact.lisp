;;;; src/compact.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Compact datom representation for reduced GC pressure.
;;;;
;;;; Datoms are the atomic unit of data and are allocated in large
;;;; numbers.  This module provides batch-oriented datom storage using
;;;; packed byte vectors (via kairos/datom:encode-datom) and typed
;;;; arrays, reducing per-datom object overhead.
;;;;
;;;;   - PACK-DATOM: encode a datom as a compact byte vector
;;;;   - UNPACK-DATOM: decode a byte vector back to a datom
;;;;   - MAKE-DATOM-ARRAY: an adjustable array for batch datom storage
;;;;   - DATOM-ARRAY-* operations for bulk processing
;;;;   - PACK-DATOM-ARRAY / UNPACK-DATOM-ARRAY: serialize/deserialize
;;;;     a collection of datoms as a single contiguous byte vector

(in-package #:kairos/compact)

(defun pack-datom (datom)
  "Encode DATOM as a compact byte vector using the standard datom encoding.
Equivalent to kairos/datom:encode-datom but provided here as a
convenience alias for the compact-storage API."
  (kairos/datom:encode-datom datom))

(defun unpack-datom (bytes &optional (offset 0))
  "Decode BYTES (from PACK-DATOM) back into a DATOM.
Returns two values: the datom and the new byte offset."
  (kairos/datom:decode-datom bytes offset))

;; ── Datom arrays for batch storage ──

(defun make-datom-array (size)
  "Create an adjustable array capable of holding SIZE datoms.
The array uses a fill-pointer so it can grow as datoms are added."
  (make-array size :adjustable t :fill-pointer 0 :initial-element nil))

(defun datom-array-push (array datom)
  "Push DATOM onto ARRAY, expanding if necessary.  Returns ARRAY."
  (vector-push-extend datom array)
  array)

(defun datom-array-length (array)
  "Return the number of datoms in ARRAY."
  (length array))

(defun datom-array-get (array index)
  "Return the datom at INDEX in ARRAY."
  (aref array index))

(defun datom-array-sort (array key-fn &optional (predicate #'eavt-key-less-p))
  "Return a new array with datoms sorted by KEY-FN (a key function
producing a sort key) using PREDICATE (default #'EAVT-KEY-LESS-P,
which compares EAVT keys element-wise)."
  (sort (copy-seq array) predicate :key key-fn))

(defun eavt-key-less-p (k1 k2)
  "Compare two EAVT keys (lists) element-wise, returning T if K1 < K2.
NIL elements are treated as less than any non-NIL value."
  (cond
    ((and (null k1) (null k2)) nil)
    ((null k1) t)
    ((null k2) nil)
    (t
     (let ((e1 (car k1)) (e2 (car k2)))
       (cond
         ((null e1) (if (null e2) (eavt-key-less-p (cdr k1) (cdr k2)) t))
         ((null e2) nil)
         ((eql e1 e2) (eavt-key-less-p (cdr k1) (cdr k2)))
         (t (if (and (realp e1) (realp e2)) (< e1 e2)
                (string-lessp (string e1) (string e2)))))))))

(defun datom-array-to-packed (array)
  "Convert a datom array to a vector of packed byte vectors.
Each element is a (vector (unsigned-byte 8)) from PACK-DATOM.
Useful for writing datoms to storage in bulk."
  (let ((packed (make-array (length array))))
    (dotimes (i (length array))
      (setf (aref packed i) (pack-datom (aref array i))))
    packed))

(defun datom-array-from-packed (packed)
  "Convert a vector of packed byte vectors back to a datom array."
  (let ((array (make-datom-array (length packed))))
    (dotimes (i (length packed))
      (datom-array-push array (unpack-datom (aref packed i))))
    array))

;; ── Contiguous packed storage ──

(defun pack-datom-batch (datoms)
  "Encode a list of datoms as a single contiguous byte vector.
Format: [4-byte count] [for each datom: 4-byte length + datom bytes].
This is more storage-efficient than per-datom vectors when persisting
large batches."
  (let* ((count (length datoms))
         (packed-list (mapcar #'pack-datom datoms))
         (total-size (+ 4 (reduce #'+ packed-list :key #'length)
                        (* 4 count))))
    (let ((buf (make-array total-size :element-type '(unsigned-byte 8)))
          (pos 0))
      ;; Count (4 bytes, big-endian)
      (setf (aref buf (+ pos 0)) (ldb (byte 8 24) count))
      (setf (aref buf (+ pos 1)) (ldb (byte 8 16) count))
      (setf (aref buf (+ pos 2)) (ldb (byte 8  8) count))
      (setf (aref buf (+ pos 3)) (ldb (byte 8  0) count))
      (incf pos 4)
      ;; Each datom: length + bytes
      (dolist (packed packed-list)
        (let ((len (length packed)))
          (setf (aref buf (+ pos 0)) (ldb (byte 8 24) len))
          (setf (aref buf (+ pos 1)) (ldb (byte 8 16) len))
          (setf (aref buf (+ pos 2)) (ldb (byte 8  8) len))
          (setf (aref buf (+ pos 3)) (ldb (byte 8  0) len))
          (incf pos 4)
          (dotimes (i len)
            (setf (aref buf (+ pos i)) (aref packed i)))
          (incf pos len)))
      buf)))

(defun unpack-datom-batch (bytes &optional (offset 0))
  "Decode a byte vector from PACK-DATOM-BATCH into a list of datoms."
  (let ((count (logior (ash (aref bytes (+ offset 0)) 24)
                       (ash (aref bytes (+ offset 1)) 16)
                       (ash (aref bytes (+ offset 2))  8)
                       (ash (aref bytes (+ offset 3))  0)))
        (pos (+ offset 4))
        (datoms '()))
    (dotimes (i count)
      (let ((len (logior (ash (aref bytes (+ pos 0)) 24)
                         (ash (aref bytes (+ pos 1)) 16)
                         (ash (aref bytes (+ pos 2))  8)
                         (ash (aref bytes (+ pos 3))  0))))
        (incf pos 4)
        (let ((datom-bytes (make-array len :element-type '(unsigned-byte 8))))
          (dotimes (j len)
            (setf (aref datom-bytes j) (aref bytes (+ pos j))))
          (incf pos len)
          (push (unpack-datom datom-bytes) datoms))))
    (nreverse datoms)))
