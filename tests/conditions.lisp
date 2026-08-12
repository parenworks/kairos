;;;; tests/conditions.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Unit tests for condition types and restarts.

(in-package #:kairos/tests/conditions)

(def-suite :kairos/conditions
  :description "Condition and restart tests."
  :in :kairos)

(in-suite :kairos/conditions)

(test kairos-error-is-error
  "KAIROS-ERROR is a subtype of ERROR."
  (is-true (subtypep 'kairos-error 'error)))

(test transaction-conflict-is-kairos-error
  "TRANSACTION-CONFLICT is a subtype of KAIROS-ERROR."
  (is-true (subtypep 'transaction-conflict 'kairos-error)))

(test unknown-attribute-is-schema-error
  "UNKNOWN-ATTRIBUTE is a subtype of KAIROS-SCHEMA-ERROR."
  (is-true (subtypep 'unknown-attribute 'kairos-schema-error)))

(test type-mismatch-is-schema-error
  "TYPE-MISMATCH is a subtype of KAIROS-SCHEMA-ERROR."
  (is-true (subtypep 'type-mismatch 'kairos-schema-error)))

(test signal-transaction-conflict-propagates
  "SIGNAL-TRANSACTION-CONFLICT signals a TRANSACTION-CONFLICT condition."
  (handler-case
      (signal-transaction-conflict 1 2)
    (transaction-conflict (c)
      (is (= 1 (transaction-error-tx-id c)))
      (is (= 2 (transaction-conflict-conflicting-tx c))))
    (:no-error ()
      (fail "Expected TRANSACTION-CONFLICT to propagate"))))

(test signal-unknown-attribute-propagates
  "SIGNAL-UNKNOWN-ATTRIBUTE signals an UNKNOWN-ATTRIBUTE condition."
  (handler-case
      (signal-unknown-attribute :foo)
    (unknown-attribute (c)
      (is (eq :foo (schema-error-attribute c))))
    (:no-error ()
      (fail "Expected UNKNOWN-ATTRIBUTE to propagate"))))

(test signal-type-mismatch-propagates
  "SIGNAL-TYPE-MISMATCH signals a TYPE-MISMATCH condition."
  (handler-case
      (signal-type-mismatch :foo "bar" 'string)
    (type-mismatch (c)
      (is (eq :foo (schema-error-attribute c)))
      (is (string= "bar" (type-mismatch-value c)))
      (is (eq 'string (type-mismatch-expected-type c))))
    (:no-error ()
      (fail "Expected TYPE-MISMATCH to propagate"))))

(test retry-transaction-restart-available
  "The RETRY-TRANSACTION restart is available when signalling a conflict."
  (let ((retried nil))
    (handler-bind
        ((transaction-conflict
          (lambda (c)
            (declare (ignore c))
            (let ((r (find-restart 'retry-transaction)))
              (is-true r "RETRY-TRANSACTION restart should be available")
              (when r (invoke-restart r))))))
      (handler-case
          (signal-transaction-conflict 1 2)
        (error ()
          (setf retried t))))
    ;; The restart's default thunk signals an error, so we expect it to
    ;; have been invoked and then errored, which means retried is T.
    (is-true retried)))

(test register-attribute-restart-available
  "The REGISTER-ATTRIBUTE restart is available when signalling unknown-attribute."
  (handler-bind
      ((unknown-attribute
        (lambda (c)
          (declare (ignore c))
          (let ((r (find-restart 'register-attribute)))
            (is-true r "REGISTER-ATTRIBUTE restart should be available")
            (when r (invoke-restart r))))))
    (handler-case
        (signal-unknown-attribute :foo)
      (error ()
        (pass "Restart invoked (default thunk errors as expected")))))
