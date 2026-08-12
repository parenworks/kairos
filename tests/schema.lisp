;;;; tests/schema.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Unit tests for the schema model.

(in-package #:kairos/tests/schema)

(def-suite :kairos/schema
  :description "Schema model tests."
  :in :kairos)

(in-suite :kairos/schema)

;; ── Attribute construction ──

(test make-attribute
  "An attribute can be constructed with type and cardinality."
  (let ((attr (make-instance 'attribute
                             :name :person/name
                             :type +type-string+
                             :cardinality +card-one+)))
    (is (eq :person/name (attribute-name attr)))
    (is (eq +type-string+ (attribute-type attr)))
    (is (eq +card-one+ (attribute-cardinality attr)))
    (is-true (attribute-indexed attr) "indexed defaults to T")
    (is-true (attribute-history attr) "history defaults to T")))

(test make-attribute-with-unique
  "An attribute can be declared unique."
  (let ((attr (make-instance 'attribute
                             :name :person/email
                             :type +type-string+
                             :cardinality +card-one+
                             :unique :identity)))
    (is (eq :identity (attribute-unique attr)))))

;; ── Schema operations ──

(test make-empty-schema
  "An empty schema has no attributes."
  (let ((schema (make-schema)))
    (is (null (schema-attribute schema :person/name)))
    (is-false (attribute-p schema :person/name))))

(test register-and-lookup
  "Registering an attribute makes it findable by name."
  (let ((schema (make-schema))
        (attr (make-instance 'attribute
                             :name :person/name
                             :type +type-string+
                             :cardinality +card-one+)))
    (register-attribute schema attr)
    (is (eq attr (schema-attribute schema :person/name)))
    (is-true (attribute-p schema :person/name))))

(test unregister-attribute
  "Unregistering an attribute removes it from the schema."
  (let ((schema (make-schema))
        (attr (make-instance 'attribute
                             :name :person/name
                             :type +type-string+
                             :cardinality +card-one+)))
    (register-attribute schema attr)
    (is-true (unregister-attribute schema :person/name))
    (is-false (attribute-p schema :person/name))
    (is-false (unregister-attribute schema :person/name))))

(test register-replaces-existing
  "Registering an attribute with an existing name replaces it."
  (let ((schema (make-schema))
        (attr1 (make-instance 'attribute :name :a :type +type-string+ :cardinality +card-one+))
        (attr2 (make-instance 'attribute :name :a :type +type-integer+ :cardinality +card-many+)))
    (register-attribute schema attr1)
    (register-attribute schema attr2)
    (is (eq attr2 (schema-attribute schema :a)))
    (is (eq +type-integer+ (attribute-type (schema-attribute schema :a))))))

;; ── Type checking ──

(test value-conforms-p-string
  "A string value conforms to a :db.type/string attribute."
  (let ((attr (make-instance 'attribute :name :a :type +type-string+ :cardinality +card-one+)))
    (is-true (value-conforms-p attr "hello"))
    (is-false (value-conforms-p attr 42))))

(test value-conforms-p-integer
  "An integer value conforms to a :db.type/integer attribute."
  (let ((attr (make-instance 'attribute :name :a :type +type-integer+ :cardinality +card-one+)))
    (is-true (value-conforms-p attr 42))
    (is-false (value-conforms-p attr "hello"))))

(test value-conforms-p-boolean
  "A boolean value conforms to a :db.type/boolean attribute."
  (let ((attr (make-instance 'attribute :name :a :type +type-boolean+ :cardinality +card-one+)))
    (is-true (value-conforms-p attr t))
    (is-true (value-conforms-p attr nil))
    (is-false (value-conforms-p attr 1))))

(test value-conforms-p-ref
  "A uint64 value conforms to a :db.type/ref attribute."
  (let ((attr (make-instance 'attribute :name :a :type +type-ref+ :cardinality +card-one+)))
    (is-true (value-conforms-p attr 42))
    (is-false (value-conforms-p attr -1))))

(test value-conforms-p-card-many
  "A :card-many attribute accepts scalars or sequences of conforming values."
  (let ((attr (make-instance 'attribute :name :tags :type +type-string+ :cardinality +card-many+)))
    (is-true (value-conforms-p attr '("a" "b" "c")))
    (is-true (value-conforms-p attr #("a" "b")))
    (is-true (value-conforms-p attr "single-string"))
    (is-false (value-conforms-p attr '(1 2 3)))))

;; ── Coercion ──

(test coerce-integer-to-string
  "An integer can be coerced to a string."
  (let ((attr (make-instance 'attribute :name :a :type +type-string+ :cardinality +card-one+)))
    (is (string= "42" (coerce-value attr 42)))))

(test coerce-string-to-integer
  "A numeric string can be coerced to an integer."
  (let ((attr (make-instance 'attribute :name :a :type +type-integer+ :cardinality +card-one+)))
    (is (= 42 (coerce-value attr "42")))))

(test coerce-integer-to-float
  "An integer can be coerced to a float."
  (let ((attr (make-instance 'attribute :name :a :type +type-float+ :cardinality +card-one+)))
    (is (= 42.0d0 (coerce-value attr 42)))))

(test coerce-non-numeric-string-fails
  "A non-numeric string cannot be coerced to an integer."
  (let ((attr (make-instance 'attribute :name :a :type +type-integer+ :cardinality +card-one+)))
    (handler-case
        (progn (coerce-value attr "hello")
               (fail "Expected TYPE-MISMATCH condition"))
      (kairos/conditions:type-mismatch ()
        (pass "TYPE-MISMATCH signalled correctly")))))

(test coerce-already-conforming-returns-value
  "Coercing a value that already conforms returns it unchanged."
  (let ((attr (make-instance 'attribute :name :a :type +type-string+ :cardinality +card-one+)))
    (is (string= "hello" (coerce-value attr "hello")))))

;; ── Schema serialization tests ──

(test encode-decode-attribute-roundtrip
  "An attribute round-trips through encode/decode."
  (let* ((original (make-instance 'attribute
                                   :name :person/name
                                   :type +type-string+
                                   :cardinality +card-one+
                                   :unique :identity
                                   :indexed t
                                   :history t
                                   :doc "Person's full name"))
         (encoded (encode-attribute original))
         (decoded (decode-attribute encoded)))
    (is (eq :person/name (attribute-name decoded)))
    (is (eq +type-string+ (attribute-type decoded)))
    (is (eq +card-one+ (attribute-cardinality decoded)))
    (is (eq :identity (attribute-unique decoded)))
    (is-true (attribute-indexed decoded))
    (is-true (attribute-history decoded))
    (is (string= "Person's full name" (attribute-doc decoded)))))

(test encode-decode-attribute-unique-nil
  "An attribute with unique=nil round-trips correctly."
  (let* ((original (make-instance 'attribute
                                   :name :person/age
                                   :type +type-integer+
                                   :cardinality +card-one+
                                   :unique nil
                                   :indexed nil
                                   :history nil
                                   :doc ""))
         (encoded (encode-attribute original))
         (decoded (decode-attribute encoded)))
    (is (eq :person/age (attribute-name decoded)))
    (is (eq +type-integer+ (attribute-type decoded)))
    (is-false (attribute-unique decoded))
    (is-false (attribute-indexed decoded))
    (is-false (attribute-history decoded))))

(test encode-decode-schema-roundtrip
  "A schema with multiple attributes round-trips through encode/decode."
  (let* ((attr1 (make-instance 'attribute
                                :name :person/name
                                :type +type-string+
                                :cardinality +card-one+
                                :doc "Name"))
         (attr2 (make-instance 'attribute
                                :name :person/age
                                :type +type-integer+
                                :cardinality +card-one+
                                :doc "Age in years"))
         (attr3 (make-instance 'attribute
                                :name :person/friends
                                :type +type-ref+
                                :cardinality +card-many+
                                :doc "Set of friend entity ids"))
         (original (make-schema attr1 attr2 attr3))
         (encoded (encode-schema original))
         (decoded (decode-schema encoded)))
    (is (eq 3 (hash-table-count (schema-attributes decoded))))
    (is-true (schema-attribute decoded :person/name))
    (is-true (schema-attribute decoded :person/age))
    (is-true (schema-attribute decoded :person/friends))
    (is (eq +type-string+ (attribute-type (schema-attribute decoded :person/name))))
    (is (eq +type-integer+ (attribute-type (schema-attribute decoded :person/age))))
    (is (eq +type-ref+ (attribute-type (schema-attribute decoded :person/friends))))
    (is (eq +card-many+ (attribute-cardinality (schema-attribute decoded :person/friends))))))

(test encode-decode-empty-schema
  "An empty schema round-trips through encode/decode."
  (let* ((original (make-schema))
         (encoded (encode-schema original))
         (decoded (decode-schema encoded)))
    (is (= 0 (hash-table-count (schema-attributes decoded))))))
