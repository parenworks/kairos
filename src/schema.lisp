;;;; src/schema.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Schema model for Kairos attributes.

(in-package #:kairos/schema)

(defclass attribute ()
  ((name        :initarg :name        :reader attribute-name
                :documentation "Keyword naming the attribute, e.g. :person/name.")
   (type        :initarg :type        :reader attribute-type
                :documentation "Value type keyword (see +TYPE-STRING+ etc.).")
   (cardinality :initarg :cardinality :reader attribute-cardinality
                :documentation "+CARD-ONE+ (single value) or +CARD-MANY+ (set of values).")
   (unique      :initarg :unique      :reader attribute-unique
                :initform nil
                :documentation "When T, the attribute has a uniqueness constraint.
:IDENTITY means the attribute identifies the entity (like a primary key);
:UNIQUE means values are unique but not identity.")
   (indexed     :initarg :indexed     :reader attribute-indexed
                :initform t
                :documentation "When T, the attribute is included in the AVET index.")
   (history     :initarg :history     :reader attribute-history
                :initform t
                :documentation "When T, historical values are retained for as-of queries.
When NIL, only the current value is kept.")
   (doc         :initarg :doc         :reader attribute-doc
                :initform ""
                :documentation "Human-readable documentation string."))
  (:documentation
   "Metaobject describing a Kairos attribute.

Attributes are the 'columns' of the EAV model.  Each attribute
declares its value type, cardinality, uniqueness, indexing, and
history retention.  The schema is mutable within a transactor session
but immutable once committed - a committed schema is part of the
database's history and can be queried as-of any transaction."))

(defclass schema ()
  ((sealed :accessor sealed-p :initform nil)
   (attributes :initarg :attributes
                :reader schema-attributes
                :initform (make-hash-table :test 'eq)
                :documentation "Hash table mapping attribute names to ATTRIBUTE objects."))
  (:documentation
   "A collection of attribute definitions.

SCHEMA-ATTRIBUTE looks up an attribute by name.
REGISTER-ATTRIBUTE adds or replaces an attribute definition.
UNREGISTER-ATTRIBUTE removes one."))

(defun make-schema (&rest attributes)
  "Create a new SCHEMA containing the given ATTRIBUTE definitions."
  (let ((schema (make-instance 'schema)))
    (dolist (attr attributes schema)
      (register-attribute schema attr))))

(defun schema-attribute (schema name)
  "Return the ATTRIBUTE named NAME in SCHEMA, or NIL if not found."
  (gethash name (schema-attributes schema)))

(defun copy-schema (schema &key sealed)
  (let ((copy (apply #'make-schema
                     (loop for a being the hash-values of (schema-attributes schema) collect a))))
    (setf (sealed-p copy) sealed)
    copy))

(defun schema-fingerprint (schema)
  "Stable identity for WAL replay, independent of registration order and docs."
  (let ((entries
          (loop for a being the hash-values of (schema-attributes schema)
                collect (list (attribute-name a) (attribute-type a)
                              (attribute-cardinality a) (attribute-unique a)
                              (attribute-indexed a) (attribute-history a)))))
    (ironclad:digest-sequence
     :sha256 (conspack:encode (sort entries #'string< :key #'first)))))

(defun register-attribute (schema attribute)
  "Add or replace ATTRIBUTE in SCHEMA.
If an attribute with the same name already exists it is replaced.
Also assigns a global fixnum ID to the attribute name for fast B-tree
key comparison (see kairos/datom:register-attribute-id)."
  (when (sealed-p schema) (error "Use APPLY-MIGRATION to change a durable schema."))
  (setf (gethash (attribute-name attribute) (schema-attributes schema))
        attribute)
  (kairos/datom:register-attribute-id (attribute-name attribute)))

(defun unregister-attribute (schema name)
  "Remove the attribute named NAME from SCHEMA.
Returns T if an attribute was removed, NIL if it was not present."
  (when (sealed-p schema) (error "Use APPLY-MIGRATION to change a durable schema."))
  (remhash name (schema-attributes schema)))

(defun attribute-p (schema name)
  "Return T if SCHEMA defines an attribute named NAME."
  (nth-value 1 (schema-attribute schema name)))

(defun value-conforms-p (attribute value)
  "Return T if VALUE conforms to ATTRIBUTE's type and cardinality.
For :CARD-MANY attributes, VALUE can be either a scalar (a single
value being asserted) or a sequence (multiple values asserted at
once).  Each element must conform to the attribute's value type.
For :CARD-ONE, VALUE must be a scalar of the correct type."
  (let ((type (attribute-type attribute))
        (card (attribute-cardinality attribute)))
    (if (eq card :db.card/many)
        (if (sequence-p value)
            (every (lambda (v) (value-type-p type v)) value)
            (value-type-p type value))
        (value-type-p type value))))

(defun sequence-p (x)
  "Return T if X is a sequence (list or vector) but not a string."
  (and (typep x 'sequence) (not (stringp x))))

(defun value-type-p (type value)
  "Return T if VALUE is of the Kairos type TYPE."
  (case type
    (:db.type/string   (stringp value))
    (:db.type/integer  (integerp value))
    (:db.type/float    (floatp value))
    (:db.type/instant  (integerp value))
    (:db.type/uuid     (stringp value))
    (:db.type/ref      (typep value '(unsigned-byte 64)))
    (:db.type/boolean  (typep value 'boolean))
    (:db.type/bytes    (typep value '(vector (unsigned-byte 8))))
    (t                  nil)))

(declaim (special *type-db*))

(defun coerce-value (attribute value)
  "Attempt to coerce VALUE to ATTRIBUTE's declared type.
Signals TYPE-MISMATCH (with a COERCE-VALUE restart) if conversion is
not possible.  Coercion is lossless only: integer→float is allowed,
float→integer only when the float has no fractional part, string→integer
only when the string parses as an integer."
  (let ((type (attribute-type attribute))
        (name (attribute-name attribute)))
    (if (value-type-p type value)
        value
        (let ((coerced (try-coerce type value)))
          (if coerced
              (values coerced t)
              (kairos/conditions:signal-type-mismatch
               name value (getf *type-db* type)
               (lambda () coerced)))))))

(defun try-coerce (type value)
  "Attempt to coerce VALUE to TYPE.  Returns the coerced value or NIL
if conversion is not possible."
  (case type
    (:db.type/string
     (when (or (integerp value) (floatp value) (symbolp value))
       (princ-to-string value)))
    (:db.type/integer
     (typecase value
       (string (handler-case (parse-integer value) (error () nil)))
       (float (when (integerp (rationalize value)) (round value)))
       (t nil)))
    (:db.type/float
     (typecase value
       (integer (coerce value 'double-float))
       (string (handler-case
                  (let ((f (read-from-string value)))
                    (when (floatp f) f))
                (error () nil)))
       (t nil)))
    (:db.type/boolean
     (typecase value
       (string (cond ((string-equal value "true") t)
                     ((string-equal value "false") nil)
                     (t nil)))
       (integer (if (= value 0) nil t))
       (t nil)))
    (:db.type/ref
     (typecase value
       (integer (when (typep value '(unsigned-byte 64)) value))
       (t nil)))
    (t nil)))

(defparameter *type-db*
  (list :db.type/string   'string
        :db.type/integer  'integer
        :db.type/float    'float
        :db.type/instant  'integer
        :db.type/uuid     'string
        :db.type/ref      '(unsigned-byte 64)
        :db.type/boolean  'boolean
        :db.type/bytes    '(vector (unsigned-byte 8)))
  "Mapping of Kairos type keywords to Common Lisp type specifiers.")

(defparameter *cardinality-db*
  (list :db.card/one :one
        :db.card/many :many)
  "Mapping of cardinality keywords to internal tags.")

(defconstant +type-string+  :db.type/string
  "Attribute value type: UTF-8 string.")
(defconstant +type-integer+ :db.type/integer
  "Attribute value type: signed integer.")
(defconstant +type-float+   :db.type/float
  "Attribute value type: double-precision float.")
(defconstant +type-instant+ :db.type/instant
  "Attribute value type: instant in time (millis since epoch).")
(defconstant +type-uuid+    :db.type/uuid
  "Attribute value type: UUID (stored as string).")
(defconstant +type-ref+     :db.type/ref
  "Attribute value type: reference to another entity (entity id).")
(defconstant +type-boolean+ :db.type/boolean
  "Attribute value type: boolean.")
(defconstant +type-bytes+   :db.type/bytes
  "Attribute value type: opaque octet vector.")

(defconstant +card-one+  :db.card/one
  "Cardinality: one value per entity.")
(defconstant +card-many+ :db.card/many
  "Cardinality: many values per entity (set semantics).")

;; ── Schema serialization ──

(defun encode-attribute (attribute)
  "Encode ATTRIBUTE into an octet vector for block storage.
Format:
  [4 bytes: attribute name length (uint32)]
  [N bytes: attribute name (UTF-8)]
  [4 bytes: type name length (uint32)]
  [N bytes: type name (UTF-8)]
  [4 bytes: cardinality name length (uint32)]
  [N bytes: cardinality name (UTF-8)]
  [1 byte: unique (0=nil, 1=:identity, 2=:unique)]
  [1 byte: indexed (0/1)]
  [1 byte: history (0/1)]
  [4 bytes: doc string length (uint32)]
  [N bytes: doc string (UTF-8)]"
  (let ((name-octets (babel:string-to-octets
                       (symbol-name (attribute-name attribute))
                       :encoding :utf-8))
        (type-octets (babel:string-to-octets
                       (symbol-name (attribute-type attribute))
                       :encoding :utf-8))
        (card-octets (babel:string-to-octets
                       (symbol-name (attribute-cardinality attribute))
                       :encoding :utf-8))
        (doc-octets (babel:string-to-octets
                      (attribute-doc attribute)
                      :encoding :utf-8)))
    (concatenate-octets
     (uint32-to-octets (length name-octets)) name-octets
     (uint32-to-octets (length type-octets)) type-octets
     (uint32-to-octets (length card-octets)) card-octets
     (vector (encode-unique (attribute-unique attribute)))
     (vector (if (attribute-indexed attribute) 1 0))
     (vector (if (attribute-history attribute) 1 0))
     (uint32-to-octets (length doc-octets)) doc-octets)))

(defun decode-attribute (octets &optional (offset 0))
  "Decode an ATTRIBUTE from OCTETS starting at OFFSET.
Returns (VALUES attribute new-offset)."
  (let ((name nil) (type nil) (card nil) (unique nil)
        (indexed nil) (history nil) (doc nil))
    (multiple-value-bind (name-len new-offset) (read-uint32 octets offset)
      (setf offset new-offset)
      (setf name (intern (babel:octets-to-string
                          (subseq octets offset (+ offset name-len))
                          :encoding :utf-8)
                         :keyword))
      (setf offset (+ offset name-len)))
    (multiple-value-bind (type-len new-offset) (read-uint32 octets offset)
      (setf offset new-offset)
      (setf type (intern (babel:octets-to-string
                          (subseq octets offset (+ offset type-len))
                          :encoding :utf-8)
                         :keyword))
      (setf offset (+ offset type-len)))
    (multiple-value-bind (card-len new-offset) (read-uint32 octets offset)
      (setf offset new-offset)
      (setf card (intern (babel:octets-to-string
                          (subseq octets offset (+ offset card-len))
                          :encoding :utf-8)
                         :keyword))
      (setf offset (+ offset card-len)))
    (setf unique (decode-unique (aref octets offset)))
    (incf offset)
    (setf indexed (= (aref octets offset) 1))
    (incf offset)
    (setf history (= (aref octets offset) 1))
    (incf offset)
    (multiple-value-bind (doc-len new-offset) (read-uint32 octets offset)
      (setf offset new-offset)
      (setf doc (babel:octets-to-string
                 (subseq octets offset (+ offset doc-len))
                 :encoding :utf-8))
      (setf offset (+ offset doc-len)))
    (values (make-instance 'attribute
                           :name name :type type :cardinality card
                           :unique unique :indexed indexed
                           :history history :doc doc)
            offset)))

(defun encode-unique (unique)
  "Encode the UNIQUE slot as a single byte."
  (cond ((null unique) 0)
        ((eq unique :identity) 1)
        ((eq unique :unique) 2)
        (t 0)))

(defun decode-unique (byte)
  "Decode the UNIQUE slot from a single byte."
  (case byte
    (0 nil)
    (1 :identity)
    (2 :unique)
    (otherwise nil)))

(defun encode-schema (schema)
  "Encode SCHEMA into an octet vector for block storage.
Format:
  [4 bytes: attribute count (uint32)]
  [variable: concatenated attribute encodings]"
  (let ((attrs '()))
    (maphash (lambda (name attr)
               (declare (ignore name))
               (push (encode-attribute attr) attrs))
             (schema-attributes schema))
    (setf attrs (nreverse attrs))
    (let ((count (length attrs)))
      (apply #'concatenate-octets
             (cons (uint32-to-octets count) attrs)))))

(defun decode-schema (octets &optional (offset 0))
  "Decode a SCHEMA from OCTETS starting at OFFSET.
Returns (VALUES schema new-offset)."
  (multiple-value-bind (count new-offset) (read-uint32 octets offset)
    (setf offset new-offset)
    (let ((schema (make-instance 'schema)))
      (dotimes (i count)
        (multiple-value-bind (attr new-offset) (decode-attribute octets offset)
          (setf offset new-offset)
          (register-attribute schema attr)))
      (values schema offset))))

;; ── Binary helpers ──

(defun uint32-to-octets (value)
  "Encode VALUE as 4 big-endian bytes."
  (make-array 4 :element-type '(unsigned-byte 8)
              :initial-contents (list (ldb (byte 8 24) value)
                                      (ldb (byte 8 16) value)
                                      (ldb (byte 8  8) value)
                                      (ldb (byte 8  0) value))))

(defun read-uint32 (buffer offset)
  "Read 4 big-endian bytes.  Returns (VALUES value new-offset)."
  (values (logior (ash (aref buffer (+ offset 0)) 24)
                  (ash (aref buffer (+ offset 1)) 16)
                  (ash (aref buffer (+ offset 2))  8)
                  (ash (aref buffer (+ offset 3))  0))
          (+ offset 4)))

(defun concatenate-octets (&rest vectors)
  "Concatenate multiple octet vectors into one."
  (let ((total (reduce #'+ vectors :key #'length :initial-value 0)))
    (let ((result (make-array total :element-type '(unsigned-byte 8)))
          (offset 0))
      (dolist (v vectors result)
        (replace result v :start1 offset)
        (incf offset (length v))))))

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'attribute-name 'function)
      "Return the keyword naming ATTRIBUTE, e.g. :PERSON/NAME.")

(setf (documentation 'attribute-type 'function)
      "Return ATTRIBUTE's value type keyword (see +TYPE-STRING+, +TYPE-INTEGER+, +TYPE-REF+).")

(setf (documentation 'attribute-cardinality 'function)
      "Return ATTRIBUTE's cardinality: +CARD-ONE+ (single value) or +CARD-MANY+ (set of values).")

(setf (documentation 'attribute-unique 'function)
      "Return ATTRIBUTE's uniqueness constraint: NIL, :IDENTITY, or :UNIQUE.")

(setf (documentation 'attribute-indexed 'function)
      "Return T if ATTRIBUTE is included in the AVET index for value lookups.")

(setf (documentation 'attribute-history 'function)
      "Return T if historical values of ATTRIBUTE are retained for as-of queries.")

(setf (documentation 'attribute-doc 'function)
      "Return ATTRIBUTE's human-readable documentation string.")

(setf (documentation 'schema-attributes 'function)
      "Return the hash table mapping attribute names (keywords) to ATTRIBUTE objects in SCHEMA.")
