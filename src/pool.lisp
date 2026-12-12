;;;; src/pool.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; A bounded connection pool over a factory function: create on
;;;; demand up to the capacity, reuse what is returned, and lend under
;;;; a lock. Built for wire clients but generic over anything with a
;;;; live/dead distinction expressed by a predicate.

(in-package #:kairos/pool)

(defclass pool ()
  ((factory :initarg :factory :reader pool-factory
     :documentation "Thunk creating one fresh connection.")
   (live-p :initarg :live-p :reader pool-live-p
     :documentation "Predicate: is a connection still usable?")
   (capacity :initarg :capacity :reader pool-capacity
     :documentation "The maximum number of simultaneously pooled
connections. Callers borrowing beyond it get a fresh, unpooled
connection (never a queue: a database client should fail fast, not
wait behind a stranger's slow query).")
   (lock :reader pool-lock :initform (bt:make-lock "pool"))
   (cond-var :reader pool-cond :initform (bt:make-condition-variable))
   (idle :accessor pool-idle :initform nil
     :documentation "Returned connections, most recently returned
first."))
  (:documentation
   "A bounded pool of connections made by FACTORY. WITH-POOLED
borrows one (reusing an idle live connection when possible) and
returns it on exit; dead connections are dropped rather than
returned."))

(defun make-pool (&key factory live-p (capacity 4))
  "Create a POOL: FACTORY makes connections, LIVE-P tests them,
CAPACITY bounds the idle set."
  (make-instance 'pool :factory factory :live-p live-p
                       :capacity capacity))

(defun borrow-connection (pool)
  "Take one connection from POOL: the newest idle live connection, a
fresh one when none is idle, and a fresh unpooled one when the pool
is at capacity (fail fast, never queue)."
  (bt:with-lock-held ((pool-lock pool))
    (loop for conn = (pop (pool-idle pool))
          ;; Drop dead connections as they surface.
          when (null conn)
            return (funcall (pool-factory pool))
          when (funcall (pool-live-p pool) conn)
            return conn)))

(defun return-connection (pool connection)
  "Return CONNECTION to POOL. Dropped silently when dead, or when the
pool is at capacity: nothing about a return may block or signal."
  (bt:with-lock-held ((pool-lock pool))
    (when (and (funcall (pool-live-p pool) connection)
               (< (length (pool-idle pool)) (pool-capacity pool)))
      (push connection (pool-idle pool))))
  connection)

(defmacro with-pooled ((var pool) &body body)
  "Run BODY with VAR bound to a connection borrowed from POOL. The
connection is returned when BODY finishes, pro or error: dead
connections are dropped by RETURN-CONNECTION itself, so a body that
killed its connection costs nothing."
  (let ((pool-var (gensym "POOL")))
    `(let ((,pool-var ,pool))
       (let ((,var (borrow-connection ,pool-var)))
         (unwind-protect
              (progn ,@body)
           (return-connection ,pool-var ,var))))))
