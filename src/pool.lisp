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
     :documentation "Upper bound including idle, borrowed and opening connections.")
   (lock :reader pool-lock :initform (bt:make-lock "pool"))
   (close-fn :initarg :close-fn :reader pool-close-fn)
   (closed :accessor pool-closed-p :initform nil)
   (reserved :accessor pool-reserved :initform 0)
   (borrowed :accessor pool-borrowed :initform nil)
   (idle :accessor pool-idle :initform nil
     :documentation "Returned connections, most recently returned
first."))
  (:documentation
   "A bounded pool of connections made by FACTORY. WITH-POOLED
borrows one (reusing an idle live connection when possible) and
returns it on exit; dead connections are dropped rather than
returned."))

(define-condition pool-exhausted (error) ()
  (:report "Connection pool is at capacity."))

(defun close-resource (connection)
  (typecase connection
    (kairos/wire:wire-client (kairos/wire:client-disconnect connection))
    (stream (close connection))))

(defun make-pool (&key factory live-p (capacity 4) (close-fn #'close-resource))
  "Create a POOL: FACTORY makes connections, LIVE-P tests them,
CAPACITY bounds live connections, CLOSE-FN disposes discarded resources."
  (check-type capacity (integer 1 *))
  (make-instance 'pool :factory factory :live-p live-p
                       :capacity capacity :close-fn close-fn))

(defun discard-resource (pool connection)
  (ignore-errors (funcall (pool-close-fn pool) connection)))

(defun close-pool (pool)
  "Close idle resources now and borrowed resources when they return."
  (let ((idle (bt:with-lock-held ((pool-lock pool))
                (setf (pool-closed-p pool) t)
                (prog1 (pool-idle pool) (setf (pool-idle pool) nil)))))
    (dolist (connection idle) (discard-resource pool connection))))

(defun borrow-connection (pool)
  "Borrow a live connection or signal POOL-EXHAUSTED without waiting."
  (let ((connection
          (bt:with-lock-held ((pool-lock pool))
            (when (pool-closed-p pool) (error "Pool is closed."))
            (when (>= (pool-reserved pool) (pool-capacity pool))
              (error 'pool-exhausted))
            (incf (pool-reserved pool))
            (pop (pool-idle pool))))
        (delivered nil))
    ;; No factory, health check or close callback runs under the pool lock.
    (unwind-protect
         (progn
           (when (and connection (not (funcall (pool-live-p pool) connection)))
             (discard-resource pool connection)
             (setf connection nil))
           (unless connection
             (setf connection (or (funcall (pool-factory pool))
                                  (error "Connection factory returned NIL."))))
           (bt:with-lock-held ((pool-lock pool))
             (when (pool-closed-p pool) (error "Pool closed while borrowing."))
             (push connection (pool-borrowed pool))
             (setf delivered t))
           connection)
      (unless delivered
        (when connection (discard-resource pool connection))
        (bt:with-lock-held ((pool-lock pool)) (decf (pool-reserved pool)))))))

(defun return-connection (pool connection)
  "Return a borrowed connection, closing it when dead or the pool is closed."
  (let ((live (ignore-errors (funcall (pool-live-p pool) connection))))
    (bt:with-lock-held ((pool-lock pool))
      (unless (member connection (pool-borrowed pool) :test #'eq)
        (error "Connection is not borrowed from this pool."))
      (setf (pool-borrowed pool) (delete connection (pool-borrowed pool) :test #'eq :count 1))
      (when (and live (not (pool-closed-p pool)))
        (decf (pool-reserved pool))
        (push connection (pool-idle pool))
        (return-from return-connection connection)))
    (discard-resource pool connection)
    (bt:with-lock-held ((pool-lock pool)) (decf (pool-reserved pool))))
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
