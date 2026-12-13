;;;; src/api.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Public API for Kairos.

(in-package #:kairos/api)

(defvar *peer* nil
  "The current peer, bound by CONNECT/WITH-DB.")
(defvar *transactor* nil
  "The current transactor, bound by CONNECT/WITH-DB.")
(defvar *rule-db* nil
  "The current rule database, bound by CONNECT/WITH-DB.")

(defun disconnect ()
  "Disconnect the current peer and close its write-ahead log."
  (when *peer*
    (kairos/peer:peer-disconnect *peer*))
  (when (and *transactor* (transactor-wal *transactor*))
    (wal-close (transactor-wal *transactor*)))
  (setf *peer* nil
        *transactor* nil
        *rule-db* nil))

(defun connect (path &key (cache-capacity 4096) schema encryption-key)
  "Open the WAL at PATH, recovering its checkpoint and subsequent writes.
Use :MEMORY for an ephemeral database. Supply the original SCHEMA on
reopen unless it is available from a checkpoint. Returns the peer."
  (when *peer* (disconnect))
  (let* ((cache (make-cache :capacity cache-capacity))
         (tx (if (eq path :memory)
                 (make-transactor :schema schema)
                 (progn
                   (ensure-directories-exist path)
                   ;; The WAL contains requests, not schema declarations.
                   ;; Without cardinalities replay could resurrect superseded values.
                   (when (and (not schema) (probe-file path)
                              (not (kairos/checkpoint:checkpoint-exists-p path))
                              (with-open-file (in path :element-type '(unsigned-byte 8))
                                (plusp (file-length in))))
                     (error "Supply :SCHEMA to reopen a WAL without a checkpoint."))
                   (kairos/checkpoint:make-transactor-with-checkpoint
                    path :schema schema :encryption-key encryption-key))))
         (peer (make-peer :transactor tx :schema (transactor-schema tx)
                          :cache cache)))
    (peer-connect peer tx)
    (setf *peer* peer
          *transactor* tx
          *rule-db* (peer-rules peer))
    peer))

(defun transact (datoms)
  "Apply DATOMS (a list of DATOMs) as a single atomic transaction.
Returns the new view and the tempid mapping as a second value."
  (unless *transactor*
    (error "No transactor connected; call CONNECT first."))
  (multiple-value-prog1 (kairos/transactor:transact *transactor* datoms)
    (when *peer*
      (kairos/peer:peer-sync *peer*))))

(defun split-view-options (args)
  "Split the Q argument property list ARGS into three values: the
property list with view options removed from its :in list, the view
option keyword (:AS-OF, :AT-TIME, :SINCE, or :HISTORY, or NIL), and the view
option's value form.

The :in list may mix input variables with at most one view option
written as a keyword/value pair. Any other keyword in :in signals an
error here, at macroexpansion time, so an unsupported :in form fails
loudly at compile time instead of silently returning wrong answers at
runtime."
  (labels ((remove-in-pair (plist pos)
             "Copy of PLIST with the key/value pair at position POS removed."
             (if (zerop pos)
                 (cddr plist)
                 (let ((copy (copy-list plist)))
                   (rplacd (nthcdr (1- pos) copy) (nthcdr (+ pos 2) copy))
                   copy))))
    (let ((pos (position :in args)))
      (if (null pos)
          (values args nil nil)
          (let ((in-list (nth (1+ pos) args))
                (vars '())
                (view-kind nil)
                (view-value nil))
            (loop with rest = in-list
                  while rest
                  for item = (pop rest)
                  do (cond
                       ((eq item :history)
                        (when view-kind
                          (error "Q: at most one view option per query, got ~S and :history"
                                 view-kind))
                        (unless rest
                          (error "Q: :history needs a value, e.g. (:history t)"))
                        (setf view-kind :history
                              view-value (pop rest)))
                       ((member item '(:as-of :since :at-time))
                        (when view-kind
                          (error "Q: at most one view option per query, got ~S and ~S"
                                 view-kind item))
                        (unless rest
                          (error "Q: ~S needs a value." item))
                        (setf view-kind item
                              view-value (pop rest)))
                       ((keywordp item)
                        (error "Q: unsupported :in option ~S (expected :as-of, :at-time, :since, or :history)"
                               item))
                       (t (push item vars))))
            (if vars
                (let ((copy (copy-list args)))
                  (setf (nth (1+ pos) copy) (nreverse vars))
                  (values copy view-kind view-value))
                (values (remove-in-pair args pos) view-kind view-value)))))))

(defmacro q (&rest args)
  "Execute a Datalog query against the current database.

ARGS is a property list with keys:
  :select   - list of return variables (required)
  :where    - list of clauses (required)
  :in       - input variables, plus at most one view option:
              (:as-of TX-ID)  query the database as of a transaction
              (:at-time MS)   query as of Unix milliseconds, inclusive
              (:since TX-ID)  only datoms asserted after a transaction
              (:history T)    all historical values, incl. retracted
  :with     - keep-but-not-return variables
  :limit    - max rows
  :offset   - rows to skip
  :order-by - ordering

Returns a list of result rows."
  (let ((explain-p (and (evenp (length args))
                        (getf args :explain))))
    (when explain-p
      (return-from q
        `(progn
           (unless *peer*
             (error "No peer connected; call CONNECT first."))
           (kairos/query/executor:explain-query
            ',(cons 'q (loop for (k v) on args by #'cddr
                             unless (eq k :explain)
                               append (list k v)))
            :db (kairos/peer:peer-db *peer*)
            :rules *rule-db*
            :schema (kairos/peer:peer-schema *peer*))))))
  (multiple-value-bind (clean-args view-kind view-value)
      (split-view-options args)
    (let ((db-expr (case view-kind
                     ((nil) '(kairos/peer:peer-db *peer*))
                     (:as-of `(kairos/transactor:db-as-of
                               (kairos/peer:peer-db *peer*) ,view-value))
                     (:at-time `(kairos/transactor:db-at-time
                                 (kairos/peer:peer-db *peer*) ,view-value))
                     (:since `(kairos/transactor:db-since
                               (kairos/peer:peer-db *peer*) ,view-value))
                     (:history '(kairos/transactor:db-history
                                 (kairos/peer:peer-db *peer*))))))
      `(progn
         (unless *peer*
           (error "No peer connected; call CONNECT first."))
         (kairos/query/executor:execute-query
          ',(cons 'q clean-args)
          :db ,db-expr
          :rules *rule-db*
          :schema (kairos/peer:peer-schema *peer*))))))

(defmacro q-first (&rest args)
  "Execute a Datalog query and return the first result row, or NIL.
Same arguments as Q."
  `(first (q ,@args)))

(defmacro q-all (&rest args)
  "Execute a Datalog query and return all result rows.
Alias for Q, made explicit for readability when all results are
expected."
  `(q ,@args))

(defun entity (eid)
  "Return the entity with id EID as a property list.
Each attribute/value pair is included."
  (unless *peer*
    (error "No peer connected; call CONNECT first."))
  (view-pull (kairos/peer:peer-db *peer*) eid))

(defun touch (entity-plist)
  "Ensure all attributes of ENTITY are loaded from the database.
In this implementation, ENTITY already loads everything eagerly,
so TOUCH is a no-op."
  entity-plist)

(defun db ()
  "Return the current database basis from *TRANSACTOR*.
This is the latest committed state."
  (unless *transactor*
    (error "No transactor connected; call CONNECT first."))
  (kairos/transactor:transactor-db *transactor*))

(defun db-as-of (tx-id)
  "Return a database view pinned to transaction TX-ID.
The view contains only datoms asserted at or before TX-ID."
  (kairos/transactor:db-as-of (db) tx-id))

(defun db-since (tx-id)
  "Return a database view containing only datoms asserted after TX-ID."
  (kairos/transactor:db-since (db) tx-id))

(defun db-history ()
  "Return a historical view that includes all values ever asserted,
not just current ones."
  (kairos/transactor:db-history (db)))

(defun db-basis ()
  "Return the current basis token, identifying a point in database
history.  Can be passed to DB-AS-OF or DB-SINCE."
  (unless *transactor*
    (error "No transactor connected; call CONNECT first."))
  (kairos/transactor:db-basis *transactor*))

(defmacro defattribute (name type &optional (cardinality :db.card/one)
                        &rest keys)
  "Define a schema attribute.
Returns an ATTRIBUTE instance suitable for inclusion in a schema."
  (let ((type-const (case type
                      (:db.type/string 'kairos/schema:+type-string+)
                      (:db.type/integer 'kairos/schema:+type-integer+)
                      (:db.type/ref 'kairos/schema:+type-ref+)
                      (t type)))
        (card-const (case cardinality
                      (:db.card/one 'kairos/schema:+card-one+)
                      (:db.card/many 'kairos/schema:+card-many+)
                      (t cardinality))))
    `(make-instance 'kairos/schema:attribute
                    :name ,name
                    :type ,type-const
                    :cardinality ,card-const
                    ,@keys)))

(defmacro defschema (&body attributes)
  "Define multiple schema attributes at once, returning a SCHEMA.
Each ATTRIBUTE is a list suitable for DEFATTRIBUTE."
  `(kairos/schema:make-schema
    ,@(loop for attr in attributes
            collect `(defattribute ,@attr))))

(defmacro with-transaction (&body body)
  "Execute BODY within a transaction.
Datoms asserted or retracted within BODY (via TX-ASSERT / TX-RETRACT)
are committed atomically when BODY returns normally.  On error, the
transaction is aborted.

After a successful commit, the peer's cached basis is synchronized so
Q sees the transaction's effects immediately."
  (let ((tx-var (gensym "TX")))
    `(let ((,tx-var *transactor*))
       (unless ,tx-var
         (error "No transactor connected; call CONNECT first."))
       (let ((kairos/transactor:*transactor* ,tx-var))
         (multiple-value-prog1
             (kairos/transactor:with-transaction ()
               ,@body)
           (when *peer*
             (kairos/peer:peer-sync *peer*)))))))

(defun tx-assert (e a v)
  "Assert the datom (E, A, V) within the current WITH-TRANSACTION body.
Datoms collected this way commit atomically when the body returns
normally."
  (kairos/transactor:tx-assert e a v))

(defun tx-retract (e a v)
  "Retract the datom (E, A, V) within the current WITH-TRANSACTION body."
  (kairos/transactor:tx-retract e a v))

(defmacro with-db ((path &key (cache-capacity 4096) schema encryption-key) &body body)
  "Connect to the database at PATH, execute BODY, then disconnect.
*PEER* and *TRANSACTOR* are bound dynamically for the duration of BODY."
  `(let ((*peer* nil) (*transactor* nil) (*rule-db* nil))
     (unwind-protect
          (progn
            (connect ,path :cache-capacity ,cache-capacity :schema ,schema
                           :encryption-key ,encryption-key)
            ,@body)
       (disconnect))))

(defmacro defrule (head &body body)
  "Define a Datalog rule.
HEAD is (rule-name . variables).
BODY is one or more clauses."
  (let ((rule-form `(defrule ,head ,@body)))
    `(let ((rule (kairos/query/parser:parse-rule ',rule-form)))
       (when *rule-db*
         (kairos/query/rules:register-rule *rule-db* rule))
       rule)))
