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

(defun connect (path &key (cache-capacity 4096) schema)
  "Connect to a Kairos database at PATH.

Creates a peer and (if a WAL file exists) a transactor for write-through.
Sets *PEER* and *TRANSACTOR* dynamically.  Returns the peer.

If PATH does not exist, a new empty database is created.
If SCHEMA is provided, it is used; otherwise an empty schema is created."
  (let* ((schema (or schema (kairos/schema:make-schema)))
         (tx (kairos/transactor:make-transactor :schema schema))
         (peer (kairos/peer:make-peer :transactor tx
                                      :schema schema
                                      :cache (kairos/cache:make-cache :capacity cache-capacity))))
    (kairos/peer:peer-connect peer tx)
    (setf *peer* peer
          *transactor* tx
          *rule-db* (kairos/peer:peer-rules peer))
    peer))

(defun disconnect ()
  "Disconnect from the current database.
Flushes the peer cache and clears *PEER* and *TRANSACTOR*."
  (when *peer*
    (kairos/peer:peer-disconnect *peer*))
  (setf *peer* nil
        *transactor* nil
        *rule-db* nil))

(defun transact (datoms)
  "Apply DATOMS (a list of DATOMs) as a single atomic transaction.
Uses the current *TRANSACTOR*.  Returns the new database basis."
  (unless *transactor*
    (error "No transactor connected; call CONNECT first."))
  (let ((result (kairos/transactor:transact *transactor* datoms)))
    (when *peer*
      (kairos/peer:peer-sync *peer*))
    result))

(defmacro q (&rest args)
  "Execute a Datalog query against the current database.

ARGS is a property list with keys:
  :select   - list of return variables (required)
  :where    - list of clauses (required)
  :in       - input variables
  :with     - keep-but-not-return variables
  :limit    - max rows
  :offset   - rows to skip
  :order-by - ordering

Returns a list of result rows."
  (let ((query-form (cons 'q args)))
    `(progn
       (unless *peer*
         (error "No peer connected; call CONNECT first."))
       (kairos/query/executor:execute-query
        ',query-form
        :db (kairos/peer:peer-db *peer*)
        :rules *rule-db*
        :schema (kairos/peer:peer-schema *peer*)))))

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
  (let ((db (kairos/peer:peer-db *peer*)))
    (let ((datoms (kairos/transactor:view-lookup-entity db eid)))
      (loop for d in datoms
            collect (kairos/datom:datom-a d)
            collect (kairos/datom:datom-v d)))))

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
Datoms asserted or retracted within BODY are committed atomically when
BODY returns normally.  On error, the transaction is aborted."
  (let ((tx-var (gensym "TX")))
    `(let ((,tx-var *transactor*))
       (unless ,tx-var
         (error "No transactor connected; call CONNECT first."))
       (let ((kairos/transactor:*transactor* ,tx-var))
         (kairos/transactor:with-transaction ()
           ,@body)))))

(defmacro with-db ((path &key (cache-capacity 4096) schema) &body body)
  "Connect to the database at PATH, execute BODY, then disconnect.
*PEER* and *TRANSACTOR* are bound dynamically for the duration of BODY."
  (let ((old-peer (gensym "OLD-PEER"))
        (old-tx (gensym "OLD-TX"))
        (old-rules (gensym "OLD-RULES")))
    `(let ((,old-peer *peer*)
           (,old-tx *transactor*)
           (,old-rules *rule-db*))
       (unwind-protect
            (progn
              (connect ,path :cache-capacity ,cache-capacity :schema ,schema)
              ,@body)
         (disconnect)
         (setf *peer* ,old-peer
               *transactor* ,old-tx
               *rule-db* ,old-rules)))))

(defmacro defrule (head &body body)
  "Define a Datalog rule.
HEAD is (rule-name . variables).
BODY is one or more clauses."
  (let ((rule-form `(defrule ,head ,@body)))
    `(let ((rule (kairos/query/parser:parse-rule ',rule-form)))
       (when *rule-db*
         (kairos/query/rules:register-rule *rule-db* rule))
       rule)))
