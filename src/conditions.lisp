;;;; src/conditions.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Condition types and restarts for Kairos.

(in-package #:kairos/conditions)

(define-condition kairos-error (error)
  ()
  (:documentation
   "Root error condition for all Kairos errors.

Every error signalled by Kairos is a subtype of KAIROS-ERROR, so
application code can establish a single handler for the entire
database without catching unrelated conditions."))

(define-condition kairos-storage-error (kairos-error)
  ((store :initarg :store :reader storage-error-store))
  (:documentation
   "Storage-layer error.  The STORE slot holds the block-store or WAL
instance where the error occurred."))

(define-condition block-not-found (kairos-storage-error)
  ((block-id :initarg :block-id :reader block-not-found-id))
  (:documentation
   "Signalled when a block ID is requested from a store but no block
with that hash exists.  Usually indicates a corrupt index or a peer
reading from a storage backend that is out of sync."))

(define-condition segment-corrupted (kairos-storage-error)
  ((segment-id :initarg :segment-id :reader segment-corrupted-id)
   (reason   :initarg :reason   :reader segment-corrupted-reason))
  (:documentation
   "Signalled when a decoded segment fails integrity checks.  The
REASON slot describes what failed (hash mismatch, truncated data,
unknown datom encoding, etc.)."))

(define-condition wal-corrupted (kairos-storage-error)
  ((position :initarg :position :reader wal-corrupted-position)
   (reason   :initarg :reason   :reader wal-corrupted-reason))
  (:documentation
   "Signalled when the WAL cannot be read past POSITION.  Recovery
should truncate the WAL to the last valid record and replay from
there."))

(define-condition kairos-transaction-error (kairos-error)
  ((tx-id :initarg :tx-id :reader transaction-error-tx-id))
  (:documentation
   "Transaction-layer error.  TX-ID is the transaction that failed,
or NIL if the error occurred before an ID was assigned."))

(define-condition transaction-conflict (kairos-transaction-error)
  ((conflicting-tx :initarg :conflicting-tx
                   :reader transaction-conflict-conflicting-tx))
  (:documentation
   "Signalled when a transaction conflicts with another that committed
first.  The RETRY-TRANSACTION restart is available, which re-attempts
the transaction from a fresh basis.  Application code can also choose
to propagate the condition."))

(define-condition transaction-aborted (kairos-transaction-error)
  ((reason :initarg :reason :reader transaction-aborted-reason))
  (:documentation
   "Signalled when a transaction is explicitly aborted (e.g. by
calling ABORT within WITH-TRANSACTION).  The transaction's effects
are discarded."))

(define-condition kairos-schema-error (kairos-error)
  ((attribute :initarg :attribute :reader schema-error-attribute))
  (:documentation
   "Schema-layer error.  The ATTRIBUTE slot names the attribute
involved in the error."))

(define-condition unknown-attribute (kairos-schema-error)
  ()
  (:documentation
   "Signalled when a datom references an attribute that is not
registered in the schema.  The REGISTER-ATTRIBUTE restart allows the
caller to define the attribute on the fly."))

(define-condition type-mismatch (kairos-schema-error)
  ((value :initarg :value :reader type-mismatch-value)
   (expected-type :initarg :expected-type :reader type-mismatch-expected-type))
  (:documentation
   "Signalled when a value does not conform to its attribute's
declared type.  The COERCE-VALUE restart attempts lossless conversion
(e.g. integer to string) if possible."))

(define-condition kairos-query-error (kairos-error)
  ()
  (:documentation
   "Query-layer error.  All parser, compiler, planner, and executor
errors are subtypes."))

(define-condition query-parse-error (kairos-query-error)
  ((form    :initarg :form    :reader query-parse-error-form)
   (reason  :initarg :reason  :reader query-parse-error-reason))
  (:documentation
   "Signalled when a query or rule cannot be parsed.  FORM is the
s-expression that failed; REASON is a human-readable explanation."))

(define-condition query-compile-error (kairos-query-error)
  ((query   :initarg :query   :reader query-compile-error-query)
   (reason  :initarg :reason  :reader query-compile-error-reason))
  (:documentation
   "Signalled when a parsed query cannot be compiled - e.g. an
unbound variable in :select that does not appear in :where, or a
clause that references an unknown attribute."))

(define-condition query-unbound-variable (kairos-query-error)
  ((variable :initarg :variable :reader query-unbound-variable-name))
  (:documentation
   "Signalled at execution time when a query variable has no binding.
This usually indicates a planner bug rather than user error, since the
compiler should catch unbound variables earlier."))

;; ── Restart helper functions ──
;;
;; These functions establish the restarts mentioned in the docstrings
;; above.  They are called by the signalling code so that handlers can
;; invoke the restarts programmatically or interactively.

(defun signal-transaction-conflict (tx-id conflicting-tx)
  "Signal a TRANSACTION-CONFLICT with a RETRY-TRANSACTION restart.
The restart re-executes the transaction body (the caller supplies a
THUNK).  If no handler invokes the restart, the condition propagates."
  (restart-bind
      ((retry-transaction
        (lambda () (error "RETRY-TRANSACTION invoked outside handler"))
        :report-function (lambda (stream)
                           (format stream "Retry the transaction from a fresh basis."))))
    (error 'transaction-conflict :tx-id tx-id :conflicting-tx conflicting-tx)))

(defun signal-unknown-attribute (name &optional register-thunk)
  "Signal an UNKNOWN-ATTRIBUTE condition with a REGISTER-ATTRIBUTE
restart.  If REGISTER-THUNK is supplied, invoking the restart calls it
to define the attribute.  If no thunk is supplied the restart signals
an error."
  (restart-bind
      ((register-attribute
        (or register-thunk
            (lambda () (error "REGISTER-ATTRIBUTE invoked without a thunk")))
        :report-function (lambda (stream)
                           (format stream "Register the attribute ~S." name))))
    (error 'unknown-attribute :attribute name)))

(defun signal-type-mismatch (attribute value expected-type &optional coerce-thunk)
  "Signal a TYPE-MISMATCH condition with a COERCE-VALUE restart.
If COERCE-THUNK is supplied, invoking the restart calls it and returns
the coerced value.  If no thunk is supplied the restart signals an
error."
  (restart-bind
      ((coerce-value
        (or coerce-thunk
            (lambda () (error "COERCE-VALUE invoked without a thunk")))
        :report-function (lambda (stream)
                           (format stream "Attempt to coerce ~S to ~S." value expected-type))))
    (error 'type-mismatch :attribute attribute :value value :expected-type expected-type)))

;;; ── Docstrings for condition slot readers ──

(setf (documentation 'storage-error-store 'function)
      "Return the block-store or WAL instance where a KAIROS-STORAGE-ERROR occurred.")

(setf (documentation 'block-not-found-id 'function)
      "Return the block ID that was requested but not found in a BLOCK-NOT-FOUND condition.")

(setf (documentation 'segment-corrupted-id 'function)
      "Return the segment ID of the corrupted segment in a SEGMENT-CORRUPTED condition.")

(setf (documentation 'segment-corrupted-reason 'function)
      "Return a description of what failed in a SEGMENT-CORRUPTED condition (hash mismatch, truncated data, etc.).")

(setf (documentation 'wal-corrupted-position 'function)
      "Return the byte position where WAL corruption was detected in a WAL-CORRUPTED condition.")

(setf (documentation 'wal-corrupted-reason 'function)
      "Return a description of the corruption in a WAL-CORRUPTED condition.")

(setf (documentation 'transaction-error-tx-id 'function)
      "Return the transaction id that failed in a KAIROS-TRANSACTION-ERROR, or NIL if before ID assignment.")

(setf (documentation 'transaction-conflict-conflicting-tx 'function)
      "Return the conflicting transaction id in a TRANSACTION-CONFLICT condition.")

(setf (documentation 'transaction-aborted-reason 'function)
      "Return the reason for abortion in a TRANSACTION-ABORTED condition.")

(setf (documentation 'schema-error-attribute 'function)
      "Return the attribute name involved in a KAIROS-SCHEMA-ERROR condition.")

(setf (documentation 'type-mismatch-value 'function)
      "Return the value that did not conform to the attribute's type in a TYPE-MISMATCH condition.")

(setf (documentation 'type-mismatch-expected-type 'function)
      "Return the expected type keyword in a TYPE-MISMATCH condition.")

(setf (documentation 'query-parse-error-form 'function)
      "Return the s-expression that failed to parse in a QUERY-PARSE-ERROR condition.")

(setf (documentation 'query-parse-error-reason 'function)
      "Return a human-readable explanation of the parse failure in a QUERY-PARSE-ERROR condition.")

(setf (documentation 'query-compile-error-query 'function)
      "Return the parsed query that failed to compile in a QUERY-COMPILE-ERROR condition.")

(setf (documentation 'query-compile-error-reason 'function)
      "Return a human-readable explanation of the compilation failure in a QUERY-COMPILE-ERROR condition.")

(setf (documentation 'query-unbound-variable-name 'function)
      "Return the unbound variable name in a QUERY-UNBOUND-VARIABLE condition.")
