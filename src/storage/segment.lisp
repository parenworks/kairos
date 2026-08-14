;;;; src/storage/segment.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Immutable index segments.

(in-package #:kairos/storage/segment)

(defstruct (segment
  (:copier nil)
  (:predicate segment-p)
  (:constructor make-segment% (id datoms count min-key max-key key-order)))
  "An immutable, sorted vector of datoms plus metadata.

Segments are the unit of index storage.  Each segment is
content-addressed and stored as a single block in the block store.
Segments are never modified in place; when new datoms are added, a
new segment is created and the old one remains available for
historical queries.

The KEY-ORDER slot holds one of :EAVT, :AEVT, :AVET, :VAET, determining
how datoms within the segment are sorted."
  (id nil :type (or null kairos/storage/block:block-id))
  (datoms (vector) :type vector)
  (count 0 :type (unsigned-byte 64))
  (min-key nil)
  (max-key nil)
  (key-order :eavt :type keyword))

(defun make-segment (datoms &key (key-order :eavt))
  "Create a new SEGMENT from DATOMS (a sequence) sorted by KEY-ORDER.
The datoms are sorted according to KEY-ORDER, and the segment's
min/max keys and count are computed automatically."
  (let* ((sorted (sort (coerce datoms 'vector)
                       (segment-comparator key-order)))
         (count (length sorted))
         (min-key (when (> count 0)
                    (kairos/datom:datom-key (aref sorted 0) key-order)))
         (max-key (when (> count 0)
                    (kairos/datom:datom-key (aref sorted (1- count)) key-order))))
    (make-segment% nil sorted count min-key max-key key-order)))

(defun segment-comparator (key-order)
  "Return a comparison function for KEY-ORDER.
The comparator returns T if its first argument should come before its
second argument when sorted under KEY-ORDER."
  (let ((key-fn (getf kairos/datom:*datom-comparators* key-order)))
    (unless key-fn
      (error "Unknown key order: ~A" key-order))
    (lambda (d1 d2)
      (datom-key-less-p (funcall key-fn d1) (funcall key-fn d2)))))

(defun datom-key-less-p (k1 k2)
  "Return T if sort key K1 is less than K2.
Keys are lists; comparison is element-wise.  Mixed types are ordered
by type rank (number < symbol < string < other) to ensure a consistent
total order even when attribute positions mix fixnum IDs and symbols."
  (cond
    ((and (null k1) (null k2)) nil)
    ((null k1) t)
    ((null k2) nil)
    ((and (numberp (car k1)) (numberp (car k2)))
     (cond
       ((< (car k1) (car k2)) t)
       ((> (car k1) (car k2)) nil)
       (t (datom-key-less-p (cdr k1) (cdr k2)))))
    ((and (symbolp (car k1)) (symbolp (car k2)))
     (cond
       ((string-lessp (car k1) (car k2)) t)
       ((string-greaterp (car k1) (car k2)) nil)
       (t (datom-key-less-p (cdr k1) (cdr k2)))))
    ((and (stringp (car k1)) (stringp (car k2)))
     (cond
       ((string-lessp (car k1) (car k2)) t)
       ((string-greaterp (car k1) (car k2)) nil)
       (t (datom-key-less-p (cdr k1) (cdr k2)))))
    (t
     (let ((r1 (seg-type-rank (car k1)))
           (r2 (seg-type-rank (car k2))))
       (cond
         ((< r1 r2) t)
         ((> r1 r2) nil)
         (t (datom-key-less-p (cdr k1) (cdr k2))))))))

(defun seg-type-rank (x)
  "Return a fixnum rank for X's type for mixed-type ordering."
  (cond
    ((null x) 0)
    ((numberp x) 1)
    ((symbolp x) 2)
    ((stringp x) 3)
    (t 4)))

(defun segment-encode (segment)
  "Encode SEGMENT into an octet vector for block storage.
Format:
  [4 bytes: key-order keyword name length (uint32)]
  [N bytes: key-order keyword name (UTF-8)]
  [4 bytes: datom count (uint32)]
  [variable: concatenated datom encodings]"
  (let* ((order-name (string-downcase (symbol-name (segment-key-order segment))))
         (order-octets (babel:string-to-octets order-name :encoding :utf-8))
         (datoms (segment-datoms segment))
         (count (length datoms)))
    (let ((parts '()))
      ;; key-order name length + name
      (push (uint32-to-octets (length order-octets)) parts)
      (push order-octets parts)
      ;; datom count
      (push (uint32-to-octets count) parts)
      ;; each datom encoded
      (dotimes (i count)
        (push (kairos/datom:encode-datom (aref datoms i)) parts))
      (apply #'concatenate-octets (nreverse parts)))))

(defun segment-decode (octets &optional schema)
  "Decode OCTETS (produced by SEGMENT-ENCODE) back into a SEGMENT.
SCHEMA is accepted for future attribute-id resolution but is not
currently required."
  (declare (ignore schema))
  (let ((offset 0))
    ;; Read key-order name
    (multiple-value-bind (order-len new-offset)
        (read-uint32 octets offset)
      (setf offset new-offset)
      (let ((order-name (babel:octets-to-string
                         (subseq octets offset (+ offset order-len))
                         :encoding :utf-8)))
        (setf offset (+ offset order-len))
        (let ((key-order (intern (string-upcase order-name) :keyword)))
          ;; Read datom count
          (multiple-value-bind (count new-offset)
              (read-uint32 octets offset)
            (setf offset new-offset)
            ;; Read each datom
            (let ((datoms (make-array count :fill-pointer 0 :adjustable t)))
              (dotimes (i count)
                (multiple-value-bind (datom new-offset)
                    (kairos/datom:decode-datom octets offset)
                  (setf offset new-offset)
                  (vector-push-extend datom datoms)))
              (make-segment datoms :key-order key-order))))))))

(defun segment-search (segment key)
  "Binary-search SEGMENT for a datom whose sort key equals KEY.
Returns the matching datom or NIL."
  (let* ((datoms (segment-datoms segment))
         (count (length datoms))
         (order (segment-key-order segment)))
    (if (zerop count)
        nil
        (binary-search datoms key order 0 (1- count)))))

(defun binary-search (datoms key order lo hi)
  "Binary search for KEY in DATOMS[LO..HI] under ORDER."
  (if (> lo hi)
      nil
      (let* ((mid (floor (+ lo hi) 2))
             (datom (aref datoms mid))
             (datom-key (kairos/datom:datom-key datom order))
             (cmp (compare-keys key datom-key)))
        (cond
          ((= cmp 0) datom)
          ((< cmp 0) (binary-search datoms key order lo (1- mid)))
          (t         (binary-search datoms key order (1+ mid) hi))))))

(defun compare-keys (k1 k2)
  "Compare two sort keys.  Returns -1, 0, or 1.
Mixed types are ordered by type rank for consistent total ordering."
  (cond
    ((and (null k1) (null k2)) 0)
    ((null k1) -1)
    ((null k2) 1)
    ((and (numberp (car k1)) (numberp (car k2)))
     (cond
       ((< (car k1) (car k2)) -1)
       ((> (car k1) (car k2)) 1)
       (t (compare-keys (cdr k1) (cdr k2)))))
    ((and (symbolp (car k1)) (symbolp (car k2)))
     (cond
       ((string-lessp (car k1) (car k2)) -1)
       ((string-greaterp (car k1) (car k2)) 1)
       (t (compare-keys (cdr k1) (cdr k2)))))
    ((and (stringp (car k1)) (stringp (car k2)))
     (cond
       ((string-lessp (car k1) (car k2)) -1)
       ((string-greaterp (car k1) (car k2)) 1)
       (t (compare-keys (cdr k1) (cdr k2)))))
    (t
     (let ((r1 (seg-type-rank (car k1)))
           (r2 (seg-type-rank (car k2))))
       (cond
         ((< r1 r2) -1)
         ((> r1 r2) 1)
         (t (compare-keys (cdr k1) (cdr k2))))))))

(defun segment-merge (seg1 seg2)
  "Merge two segments with the same key-order into a new segment.
The inputs are unchanged; a new segment is returned.  If the key
orders differ, an error is signalled."
  (unless (eq (segment-key-order seg1) (segment-key-order seg2))
    (error "Cannot merge segments with different key orders: ~A and ~A"
           (segment-key-order seg1) (segment-key-order seg2)))
  (let* ((d1 (segment-datoms seg1))
         (d2 (segment-datoms seg2))
         (n1 (length d1))
         (n2 (length d2))
         (merged (make-array (+ n1 n2) :fill-pointer 0 :adjustable t))
         (cmp (segment-comparator (segment-key-order seg1)))
         (i 0) (j 0))
    (loop while (and (< i n1) (< j n2)) do
      (if (funcall cmp (aref d1 i) (aref d2 j))
          (progn (vector-push (aref d1 i) merged) (incf i))
          (progn (vector-push (aref d2 j) merged) (incf j))))
    (loop while (< i n1) do
      (vector-push (aref d1 i) merged) (incf i))
    (loop while (< j n2) do
      (vector-push (aref d2 j) merged) (incf j))
    (make-segment merged :key-order (segment-key-order seg1))))

(defun segment-split (segment)
  "Split SEGMENT into two segments at its midpoint.
Returns (VALUES seg-left seg-right).  The input is unchanged."
  (let* ((datoms (segment-datoms segment))
         (count (length datoms))
         (mid (floor count 2))
         (order (segment-key-order segment)))
    (values
     (make-segment (subseq datoms 0 mid) :key-order order)
     (make-segment (subseq datoms mid) :key-order order))))

(defun segment-empty-p (segment)
  "Return T if SEGMENT contains no datoms."
  (zerop (segment-count segment)))

;; ── Binary encoding helpers ──

(defun uint32-to-octets (value)
  "Encode VALUE as 4 big-endian bytes."
  (make-array 4 :element-type '(unsigned-byte 8)
              :initial-contents (list (ldb (byte 8 24) value)
                                      (ldb (byte 8 16) value)
                                      (ldb (byte 8  8) value)
                                      (ldb (byte 8  0) value))))

(defun read-uint32 (buffer offset)
  "Read 4 big-endian bytes from BUFFER at OFFSET.
Returns (VALUES value new-offset)."
  (values (logior (ash (aref buffer (+ offset 0)) 24)
                  (ash (aref buffer (+ offset 1)) 16)
                  (ash (aref buffer (+ offset 2))  8)
                  (ash (aref buffer (+ offset 3))  0))
          (+ offset 4)))

(defun concatenate-octets (&rest vectors)
  "Concatenate multiple octet vectors into one."
  (let ((total (reduce #'+ vectors :key #'length)))
    (let ((result (make-array total :element-type '(unsigned-byte 8)))
          (offset 0))
      (dolist (v vectors result)
        (replace result v :start1 offset)
        (incf offset (length v))))))

(defparameter *segment-threshold* 1024
  "Maximum number of datoms per segment before it is split.
Tune this based on expected datom size and block size.")

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'segment-id 'function)
      "Return the BLOCK-ID (content address) of SEGMENT, or NIL if not yet stored.")

(setf (documentation 'segment-datoms 'function)
      "Return the sorted vector of datoms contained in SEGMENT.")

(setf (documentation 'segment-count 'function)
      "Return the number of datoms in SEGMENT.")

(setf (documentation 'segment-min-key 'function)
      "Return the minimum sort key among datoms in SEGMENT.")

(setf (documentation 'segment-max-key 'function)
      "Return the maximum sort key among datoms in SEGMENT.")

(setf (documentation 'segment-key-order 'function)
      "Return the sort order of SEGMENT: :EAVT, :AEVT, :AVET, or :VAET.")
