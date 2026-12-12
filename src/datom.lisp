;;;; src/datom.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; The EAV tuple model - the atomic unit of data in Kairos.

(in-package #:kairos/datom)

;; ── Value type tags ──
;;
;; Each tag is a single byte that identifies the encoding of the
;; value that follows.  Tags are assigned sequentially and never
;; reused - adding a new type always gets a new tag so old data
;; remains decodable.

(defconstant +tag-nil+     0 "Value type tag: nil / no value.")
(defconstant +tag-string+  1 "Value type tag: UTF-8 string.")
(defconstant +tag-integer+ 2 "Value type tag: signed 64-bit integer.")
(defconstant +tag-float+   3 "Value type tag: double-precision float.")
(defconstant +tag-boolean+ 4 "Value type tag: boolean.")
(defconstant +tag-ref+     5 "Value type tag: entity reference (uint64).")
(defconstant +tag-bytes+   6 "Value type tag: opaque octet vector.")
(defconstant +tag-uuid+    7 "Value type tag: UUID (stored as string).")
(defconstant +tag-instant+ 8 "Value type tag: instant (signed 64-bit millis since epoch).")

(defstruct (datom
  (:constructor make-datom (e a v &optional (tx 0) (added-p t)))
  (:copier nil)
  (:predicate datom-p))
  "A single EAV assertion or retraction.

E        - entity id (unsigned 64-bit integer)
A        - attribute name (symbol, e.g. :person/name)
V        - value (type depends on the attribute's schema declaration)
TX       - transaction id in which the datom was asserted/retracted
ADDED-P  - T for an assertion, NIL for a retraction

Datoms are immutable.  Two datoms are equal (by DATOM=) when all five
slots match.  For indexing, datoms are sorted by one of four key
functions (EAVT, AEVT, AVET, VAET) depending on which covering index
they participate in."
  (e 0 :type (or (unsigned-byte 64) string symbol))
  (a nil :type symbol)
  (v nil :type t)
  (tx 0 :type (unsigned-byte 64))
  (added-p t :type boolean))

;; ── Attribute ID registry ──
;;
;; Each attribute name (keyword symbol) is assigned a unique fixnum ID
;; at registration time.  This ID is used in B-tree sort keys instead
;; of the symbol itself, so that key comparison uses fast numeric (<)
;; instead of STRING< on symbol names.  The mapping is global because
;; attribute names are globally unique keywords.

(defvar *attribute-ids* (make-hash-table :test 'eq :synchronized t)
  "Hash table mapping attribute name (symbol) → fixnum ID.")

(defvar *id-attributes* (make-array 0 :adjustable t :fill-pointer 0)
  "Vector mapping fixnum ID → attribute name (symbol).")

(defvar *next-attribute-id* 0
  "Next attribute ID to assign.")

(defvar *attribute-lock* (bt:make-lock "attribute-registry"))

(declaim (inline attribute-id attribute-name-for-id))

(defun attribute-id (name)
  "Return the fixnum ID for attribute NAME, or NIL if unregistered."
  (gethash name *attribute-ids*))

(defun attribute-name-for-id (id)
  "Return the attribute name (symbol) for fixnum ID, or NIL."
  (bt:with-lock-held (*attribute-lock*)
    (when (and (>= id 0) (< id (length *id-attributes*)))
      (aref *id-attributes* id))))

(defun register-attribute-id (name)
  "Assign a fixnum ID to attribute NAME if not already assigned.
Returns the ID.  Called automatically by schema:register-attribute."
  (declare (optimize (speed 3) (safety 0)))
  (bt:with-lock-held (*attribute-lock*)
    (or (gethash name *attribute-ids*)
        (let ((id *next-attribute-id*))
          (vector-push-extend name *id-attributes*)
          (incf *next-attribute-id*)
          (setf (gethash name *attribute-ids*) id)))))

(defun datom= (d1 d2)
  "Return T if D1 and D2 are the same datom (all five slots equal)."
  (and (eql (datom-e d1) (datom-e d2))
       (eq  (datom-a d1) (datom-a d2))
       (equalp (datom-v d1) (datom-v d2))
       (eql (datom-tx d1) (datom-tx d2))
       (eq  (datom-added-p d1) (datom-added-p d2))))

(defun datom-key (datom order)
  "Return a sort key for DATOM under the given index ORDER.

ORDER is one of :eavt, :aevt, :avet, :vaet.  The key is a list of
comparable values suitable for passing to CL:SORT or
SERAPEUM:ORDERED-SET.

The attribute position in the key uses a fixnum ID (via
ATTRIBUTE-ID) instead of the symbol name, so that B-tree key
comparison uses fast numeric (<) instead of STRING<."
  (ecase order
    (:eavt (eavt-key datom))
    (:aevt (aevt-key datom))
    (:avet (avet-key datom))
    (:vaet (vaet-key datom))))

(declaim (inline attr-id-or-self))

(defun attr-id-or-self (a)
  "Return the fixnum ID for attribute A, or A itself if unregistered.
This allows keys to work even before schema registration (e.g. in
tests), falling back to symbol comparison."
  (declare (optimize (speed 3) (safety 0)))
  (let ((id (gethash a *attribute-ids*)))
    (if id id a)))

(defun eavt-key (datom)
  "Return the EAVT sort key: (E AID V TX).
AID is the fixnum attribute ID (falls back to the symbol if unregistered)."
  (list (datom-e datom) (attr-id-or-self (datom-a datom))
        (datom-v datom) (datom-tx datom)))

(defun aevt-key (datom)
  "Return the AEVT sort key: (AID E V TX)."
  (list (attr-id-or-self (datom-a datom)) (datom-e datom)
        (datom-v datom) (datom-tx datom)))

(defun avet-key (datom)
  "Return the AVET sort key: (AID V E TX)."
  (list (attr-id-or-self (datom-a datom)) (datom-v datom)
        (datom-e datom) (datom-tx datom)))

(defun vaet-key (datom)
  "Return the VAET sort key: (V AID E TX)."
  (list (datom-v datom) (attr-id-or-self (datom-a datom))
        (datom-e datom) (datom-tx datom)))

;; ── Binary encoding primitives ──
;;
;; All multi-byte integers are encoded big-endian (network byte order)
;; for consistency and portability across architectures.

(declaim (inline write-uint64 write-uint32 write-uint8 write-bytes
                read-uint64 read-uint32 read-uint8))

(defun write-uint64 (value buffer offset)
  "Write VALUE as 8 big-endian bytes into BUFFER at OFFSET.
Returns the new offset."
  (declare (type (unsigned-byte 64) value)
           (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type fixnum offset)
           (optimize (speed 3) (safety 0)))
  (setf (aref buffer (+ offset 0)) (ldb (byte 8 56) value)
        (aref buffer (+ offset 1)) (ldb (byte 8 48) value)
        (aref buffer (+ offset 2)) (ldb (byte 8 40) value)
        (aref buffer (+ offset 3)) (ldb (byte 8 32) value)
        (aref buffer (+ offset 4)) (ldb (byte 8 24) value)
        (aref buffer (+ offset 5)) (ldb (byte 8 16) value)
        (aref buffer (+ offset 6)) (ldb (byte 8  8) value)
        (aref buffer (+ offset 7)) (ldb (byte 8  0) value))
  (+ offset 8))

(defun write-uint32 (value buffer offset)
  "Write VALUE as 4 big-endian bytes into BUFFER at OFFSET.
Returns the new offset."
  (declare (type (unsigned-byte 32) value)
           (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type fixnum offset)
           (optimize (speed 3) (safety 0)))
  (setf (aref buffer (+ offset 0)) (ldb (byte 8 24) value)
        (aref buffer (+ offset 1)) (ldb (byte 8 16) value)
        (aref buffer (+ offset 2)) (ldb (byte 8  8) value)
        (aref buffer (+ offset 3)) (ldb (byte 8  0) value))
  (+ offset 4))

(defun write-uint8 (value buffer offset)
  "Write VALUE as a single byte into BUFFER at OFFSET.
Returns the new offset."
  (declare (type (unsigned-byte 8) value)
           (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type fixnum offset)
           (optimize (speed 3) (safety 0)))
  (setf (aref buffer offset) value)
  (+ offset 1))

(defun write-bytes (bytes buffer offset)
  "Write BYTES (an octet vector) into BUFFER at OFFSET.
Returns the new offset."
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer bytes)
           (type fixnum offset)
           (optimize (speed 3) (safety 0)))
  (replace buffer bytes :start1 offset)
  (+ offset (length bytes)))

(defun read-uint64 (buffer offset)
  "Read 8 big-endian bytes from BUFFER at OFFSET.
Returns (VALUES value new-offset)."
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type fixnum offset)
           (optimize (speed 3) (safety 2)))
  (values (logior (ash (aref buffer (+ offset 0)) 56)
                  (ash (aref buffer (+ offset 1)) 48)
                  (ash (aref buffer (+ offset 2)) 40)
                  (ash (aref buffer (+ offset 3)) 32)
                  (ash (aref buffer (+ offset 4)) 24)
                  (ash (aref buffer (+ offset 5)) 16)
                  (ash (aref buffer (+ offset 6))  8)
                  (ash (aref buffer (+ offset 7))  0))
          (+ offset 8)))

(defun read-uint32 (buffer offset)
  "Read 4 big-endian bytes from BUFFER at OFFSET.
Returns (VALUES value new-offset)."
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type fixnum offset)
           (optimize (speed 3) (safety 2)))
  (values (logior (ash (aref buffer (+ offset 0)) 24)
                  (ash (aref buffer (+ offset 1)) 16)
                  (ash (aref buffer (+ offset 2))  8)
                  (ash (aref buffer (+ offset 3))  0))
          (+ offset 4)))

(defun read-uint8 (buffer offset)
  "Read a single byte from BUFFER at OFFSET.
Returns (VALUES value new-offset)."
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type fixnum offset)
           (optimize (speed 3) (safety 2)))
  (values (aref buffer offset) (+ offset 1)))

(defun read-bytes (buffer offset length)
  "Read LENGTH bytes from BUFFER at OFFSET.
Returns (VALUES sub-vector new-offset)."
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type fixnum offset length)
           (optimize (speed 3) (safety 2)))
  (values (subseq buffer offset (+ offset length))
          (+ offset length)))

;; ── Value encoding ──
;;
;; Each value is encoded as: [1 byte: type tag] [variable: value data]
;; The type tag determines how the value data is interpreted.

(defun encode-value (value buffer offset)
  "Encode VALUE into BUFFER at OFFSET with a type tag.
Returns the new offset.  The encoding is:
  [1 byte: type tag] [variable: value-specific encoding]"
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type fixnum offset)
           (optimize (speed 3) (safety 1)))
  (cond
    ((null value)
     (write-uint8 +tag-nil+ buffer offset))
    ((stringp value)
     (let* ((octets (babel:string-to-octets value :encoding :utf-8))
            (len (length octets)))
       (setf offset (write-uint8 +tag-string+ buffer offset))
       (setf offset (write-uint32 len buffer offset))
       (write-bytes octets buffer offset)))
    ((typep value '(unsigned-byte 64))
     (setf offset (write-uint8 +tag-ref+ buffer offset))
     (write-uint64 value buffer offset))
    ((integerp value)
     (setf offset (write-uint8 +tag-integer+ buffer offset))
     ;; Encode signed 64-bit using two's complement
     (let ((unsigned (ldb (byte 64 0) value)))
       (write-uint64 unsigned buffer offset)))
    ((floatp value)
     (setf offset (write-uint8 +tag-float+ buffer offset))
     (let ((bits (ieee-floats:encode-float64 (coerce value 'double-float))))
       (write-uint64 bits buffer offset)))
    ((typep value 'boolean)
     (setf offset (write-uint8 +tag-boolean+ buffer offset))
     (write-uint8 (if value 1 0) buffer offset))
    ((typep value '(vector (unsigned-byte 8)))
     (let ((len (length value)))
       (setf offset (write-uint8 +tag-bytes+ buffer offset))
       (setf offset (write-uint32 len buffer offset))
       (write-bytes value buffer offset)))
    (t (error "Cannot encode value of type ~A" (type-of value)))))

(defun decode-value (buffer offset)
  "Decode a type-tagged value from BUFFER at OFFSET.
Returns (VALUES value new-offset)."
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type fixnum offset)
           (optimize (speed 3) (safety 1)))
  (multiple-value-bind (tag offset) (read-uint8 buffer offset)
    (ecase tag
      (#.+tag-nil+
       (values nil offset))
      (#.+tag-string+
       (multiple-value-bind (len offset) (read-uint32 buffer offset)
         (multiple-value-bind (octets offset) (read-bytes buffer offset len)
           (values (babel:octets-to-string octets :encoding :utf-8) offset))))
      (#.+tag-integer+
       (multiple-value-bind (unsigned offset) (read-uint64 buffer offset)
         ;; Decode signed 64-bit two's complement
         (values (if (logbitp 63 unsigned)
                     (- unsigned (expt 2 64))
                     unsigned)
                 offset)))
      (#.+tag-float+
       (multiple-value-bind (bits offset) (read-uint64 buffer offset)
         (values (ieee-floats:decode-float64 bits) offset)))
      (#.+tag-boolean+
       (multiple-value-bind (byte offset) (read-uint8 buffer offset)
         (values (= byte 1) offset)))
      (#.+tag-ref+
       (read-uint64 buffer offset))
      (#.+tag-bytes+
       (multiple-value-bind (len offset) (read-uint32 buffer offset)
         (read-bytes buffer offset len))))))

;; ── Full datom encoding ──
;;
;; Format:
;;   [8 bytes: E (uint64, big-endian)]
;;   [4 bytes: attribute name length (uint32)]
;;   [N bytes: attribute name (UTF-8)]
;;   [1 byte: value type tag]
;;   [variable: value data]
;;   [8 bytes: TX (uint64, big-endian)]
;;   [1 byte: added-p (0 or 1)]

(defun compute-datom-size (datom)
  "Compute the encoded size in bytes of DATOM."
  (let ((attr-octets (babel:string-to-octets
                       (symbol-name (datom-a datom))
                       :encoding :utf-8)))
    (+ 8                              ; E
       4                              ; attribute name length
       (length attr-octets)           ; attribute name
       1                              ; value type tag
       (compute-value-size (datom-v datom))
       8                              ; TX
       1)))                           ; added-p

(defun compute-value-size (value)
  "Compute the encoded size in bytes of VALUE (excluding the type tag)."
  (cond
    ((null value) 0)
    ((stringp value) (+ 4 (length (babel:string-to-octets value :encoding :utf-8))))
    ((typep value '(unsigned-byte 64)) 8)
    ((integerp value) 8)
    ((floatp value) 8)
    ((typep value 'boolean) 1)
    ((typep value '(vector (unsigned-byte 8))) (+ 4 (length value)))
    (t (error "Cannot compute size for value of type ~A" (type-of value)))))

(defun encode-datom (datom)
  "Encode DATOM into a compact octet vector for storage.
The encoding is a tagged record: 8 bytes for E, a length-prefixed
attribute name, a type-tagged value field, 8 bytes for TX, and 1 byte
for ADDED-P.  All multi-byte integers are big-endian."
  (let* ((size (compute-datom-size datom))
         (buffer (make-array size :element-type '(unsigned-byte 8)))
         (offset 0))
    (declare (type fixnum offset))
    (setf offset (write-uint64 (datom-e datom) buffer offset))
    (let* ((attr-octets (babel:string-to-octets
                          (symbol-name (datom-a datom))
                          :encoding :utf-8))
           (attr-len (length attr-octets)))
      (setf offset (write-uint32 attr-len buffer offset))
      (setf offset (write-bytes attr-octets buffer offset)))
    (setf offset (encode-value (datom-v datom) buffer offset))
    (setf offset (write-uint64 (datom-tx datom) buffer offset))
    (setf offset (write-uint8 (if (datom-added-p datom) 1 0) buffer offset))
    buffer))

(defun decode-datom (octets &optional (offset 0) schema)
  "Decode OCTETS (produced by ENCODE-DATOM) back into a DATOM.
OFFSET is the byte offset to start reading from (default 0).
Returns (VALUES datom new-offset).
SCHEMA is accepted for future attribute-id resolution but is not
currently required - the attribute name is stored as a string."
  (declare (ignore schema))
  (let ((e 0) (a nil) (v nil) (tx 0) (added-p t))
    (declare (type fixnum offset) (type (unsigned-byte 64) e tx))
    (multiple-value-setq (e offset) (read-uint64 octets offset))
    (multiple-value-bind (attr-len new-offset) (read-uint32 octets offset)
      (setf offset new-offset)
      (multiple-value-bind (attr-octets new-offset) (read-bytes octets offset attr-len)
        (setf offset new-offset)
        (setf a (intern (babel:octets-to-string attr-octets :encoding :utf-8)
                        :keyword))))
    (multiple-value-setq (v offset) (decode-value octets offset))
    (multiple-value-setq (tx offset) (read-uint64 octets offset))
    (multiple-value-bind (flag new-offset) (read-uint8 octets offset)
      (setf offset new-offset)
      (setf added-p (= flag 1)))
    (values (make-datom e a v tx added-p) offset)))

(defparameter *datom-comparators*
  (list :eavt #'eavt-key
        :aevt #'aevt-key
        :avet #'avet-key
        :vaet #'vaet-key)
  "Alist mapping index order keywords to their key functions.")

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'make-datom 'function)
      "Create a new DATOM with entity E, attribute A, value V, transaction id TX (default 0), and added-p flag (default T). When ADDED-P is NIL, the datom represents a retraction.")

(setf (documentation 'datom-e 'function)
      "Return the entity id of DATOM - an unsigned 64-bit integer identifying the entity this datom pertains to.")

(setf (documentation 'datom-a 'function)
      "Return the attribute name of DATOM - a keyword symbol such as :PERSON/NAME.")

(setf (documentation 'datom-v 'function)
      "Return the value of DATOM. The type depends on the attribute's schema declaration (string, integer, ref, etc.).")

(setf (documentation 'datom-tx 'function)
      "Return the transaction id of DATOM - the transaction in which the datom was asserted or retracted.")

(setf (documentation 'datom-added-p 'function)
      "Return T if DATOM is an assertion, NIL if it is a retraction.")
