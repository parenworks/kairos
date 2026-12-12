;;;; src/transactor.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; The transactor: single-writer, append-only, durable.

(in-package #:kairos/transactor)

;; ── Basis ──

(defclass basis ()
  ((tx-id     :reader basis-tx-id :initarg :tx-id :initform 0
              :documentation "Transaction id of the last committed transaction.")
   (indexes   :reader basis-indexes :initarg :indexes
              :initform (list :eavt (kairos/index/eavt:make-eavt-index)
                              :aevt (kairos/index/aevt:make-aevt-index)
                              :avet (kairos/index/avet:make-avet-index)
                              :vaet (kairos/index/vaet:make-vaet-index))
              :documentation "Alist of index keyword → index object.")
   (schema    :reader basis-schema :initarg :schema
              :initform (kairos/schema:make-schema)
              :documentation "Schema at this basis point.")
   (fulltext  :reader basis-fulltext :initarg :fulltext
              :initform (make-hash-table :test 'eq)
              :documentation "The full-text index: attribute to word to
entity to count, folded per transaction alongside the stats.")
   (stats     :reader basis-stats :initarg :stats
              :initform (make-hash-table :test 'eq)
              :documentation "Per-attribute statistics for the planner:
an eq hash of attribute name to a plist (:count n :min x :max y).
COUNT tracks active assertions; MIN and MAX are the extremes seen
(numbers or strings; other value types carry no range). Retractions
decrement the count; the range is a monotone approximation, good
enough for estimation and predicate pushdown bounds."))
  (:documentation
   "A database basis: an immutable snapshot of the database at a specific
transaction.  The transactor publishes a new basis after each committed
transaction; peers read from the latest published basis.

A basis is identified by its TX-ID and contains the four indexes, the
schema, and the per-attribute statistics as of that transaction.  The
indexes contain ALL datoms - both assertions (added-p=t) and
retractions (added-p=nil) - so that time-travel views can be
constructed without copying data."))

(defun make-basis (&key tx-id indexes schema stats fulltext)
  "Create a new BASIS."
  (make-instance 'basis :tx-id (or tx-id 0)
                        :indexes (or indexes
                                     (list :eavt (kairos/index/eavt:make-eavt-index)
                                           :aevt (kairos/index/aevt:make-aevt-index)
                                           :avet (kairos/index/avet:make-avet-index)
                                           :vaet (kairos/index/vaet:make-vaet-index)))
                        :schema (or schema (kairos/schema:make-schema))
                        :stats (or stats (make-hash-table :test 'eq))
                        :fulltext (or fulltext
                                      (make-hash-table :test 'eq))))

(defun basis-index (basis keyword)
  "Return the index named KEYWORD from BASIS.
Works on both BASIS and BASIS-VIEW objects."
  (if (typep basis 'basis-view)
      (basis-view-index basis keyword)
      (getf (basis-indexes basis) keyword)))

(defun basis-empty-p (basis)
  "Return T if BASIS has no datoms in any index.
Works on both BASIS and BASIS-VIEW objects."
  (if (typep basis 'basis-view)
      (basis-view-empty-p basis)
      (and (kairos/index/eavt:eavt-empty-p (basis-index basis :eavt))
           (kairos/index/aevt:aevt-empty-p (basis-index basis :aevt))
           (kairos/index/avet:avet-empty-p (basis-index basis :avet))
           (kairos/index/vaet:vaet-empty-p (basis-index basis :vaet)))))

;; ── Basis views (time travel) ──

(defclass basis-view ()
  ((source    :reader basis-view-source :initarg :source
              :documentation "The underlying basis containing all datoms.")
   (tx-min   :reader basis-view-tx-min :initarg :tx-min :initform 0
              :documentation "Minimum tx-id (inclusive) for datoms in this view.")
   (tx-max   :reader basis-view-tx-max :initarg :tx-max :initform most-positive-fixnum
              :documentation "Maximum tx-id (inclusive) for datoms in this view.")
   (history-p :reader basis-view-history-p :initarg :history-p :initform nil
              :documentation "When T, include retractions (added-p=nil) in results.
When NIL (the default), only active assertions are visible."))
  (:documentation
   "A filtered view of a basis for time-travel queries.

The view does not copy data - it filters results from the source basis
on the fly.  TX-MIN and TX-MAX restrict the visible transaction range.
HISTORY-P controls whether retractions are visible.

A 'current' view (the default from TRANSACTOR-DB) has tx-min=0,
tx-max=latest, history-p=nil - it shows only the currently active
datoms.  DB-AS-OF creates a view pinned to a past transaction.
DB-HISTORY creates a view with history-p=t."))

(defun make-basis-view (source &key tx-min tx-max history-p)
  "Create a BASIS-VIEW over SOURCE."
  (make-instance 'basis-view :source source
                             :tx-min (or tx-min 0)
                             :tx-max (or tx-max most-positive-fixnum)
                             :history-p history-p))

(defun basis-view-tx-id (view)
  "Return the tx-id of the view (the tx-max of its source)."
  (basis-tx-id (basis-view-source view)))

(defmethod basis-view-source ((basis basis))
  "A plain basis is its own source."
  basis)

(defmethod basis-tx-id ((view basis-view))
  "Return the tx-id of a BASIS-VIEW."
  (basis-view-tx-id view))

(defmethod basis-schema ((view basis-view))
  "Return the schema of a BASIS-VIEW."
  (basis-view-schema view))

(defun basis-view-schema (view)
  "Return the schema of the view's source basis."
  (basis-schema (basis-view-source view)))

(defun basis-view-index (view keyword)
  "Return the index named KEYWORD from the view's source basis."
  (basis-index (basis-view-source view) keyword))

(defun basis-view-empty-p (view)
  "Return T if the view has no active datoms."
  (null (view-scan-datoms view)))

(defun datom-in-view-p (datom view)
  "Return T if DATOM is visible in VIEW.
A datom is visible when:
  - Its tx-id is in [tx-min, tx-max]
  - If history-p is nil, it must be an active assertion (added-p=t)
    and not retracted by a later datom in the view's range."
  (let ((tx (kairos/datom:datom-tx datom))
        (tx-min (basis-view-tx-min view))
        (tx-max (basis-view-tx-max view)))
    (and (>= tx tx-min) (<= tx tx-max)
         (or (basis-view-history-p view)
             (and (kairos/datom:datom-added-p datom)
                  (not (datom-retracted-in-view-p datom view)))))))

(defun datom-retracted-in-view-p (datom view)
  "Return T if DATOM has been retracted by a later transaction in VIEW.
A retraction matches when (e, a, v) are all equal and the retraction's
tx is greater than the datom's tx and within the view's range."
  (let ((e (kairos/datom:datom-e datom))
        (a (kairos/datom:datom-a datom))
        (v (kairos/datom:datom-v datom))
        (tx (kairos/datom:datom-tx datom))
        (tx-max (basis-view-tx-max view))
        (eavt (basis-view-index view :eavt)))
    ;; Search the EAVT index for datoms matching (e, a, v)
    ;; and check if any is a retraction with tx > datom's tx
    (some (lambda (d)
            (and (not (kairos/datom:datom-added-p d))
                 (> (kairos/datom:datom-tx d) tx)
                 (<= (kairos/datom:datom-tx d) tx-max)
                 (= (kairos/datom:datom-e d) e)
                 (eq (kairos/datom:datom-a d) a)
                 (equalp (kairos/datom:datom-v d) v)))
          (kairos/index/eavt:eavt-search eavt e a v))))

(defun view-filter-datoms (datoms view)
  "Filter DATOMS to only those visible in VIEW."
  (remove-if-not (lambda (d) (datom-in-view-p d view)) datoms))

(defun view-scan-datoms (view)
  "Return all visible datoms in VIEW by scanning the EAVT index."
  (let* ((eavt (basis-view-index view :eavt))
         (all (kairos/index/eavt:eavt-range eavt 0 most-positive-fixnum)))
    (view-filter-datoms all view)))

;; ── View-aware index lookups ──
;;
;; These functions mirror the index lookup functions but filter results
;; through the view's tx-range and history-p settings.  Use these when
;; querying through a basis-view (e.g., from DB-AS-OF or DB-HISTORY).

(defun view-lookup-entity (view entity-id)
  "Return all active datoms for ENTITY-ID visible in VIEW."
  (view-filter-datoms
   (kairos/index/eavt:eavt-lookup-entity (basis-view-index view :eavt) entity-id)
   view))

(defun view-search-eavt (view e a &optional v)
  "Search VIEW's EAVT index for datoms matching E, A, and optionally V."
  (view-filter-datoms
   (kairos/index/eavt:eavt-search (basis-view-index view :eavt) e a v)
   view))

(defun view-range-eavt (view e-min e-max)
  "Range scan VIEW's EAVT index for entities in [E-MIN, E-MAX]."
  (view-filter-datoms
   (kairos/index/eavt:eavt-range (basis-view-index view :eavt) e-min e-max)
   view))

(defun view-lookup-attribute (view attribute)
  "Return all active datoms with ATTRIBUTE visible in VIEW."
  (view-filter-datoms
   (kairos/index/aevt:aevt-lookup-attribute (basis-view-index view :aevt) attribute)
   view))

(defun view-lookup-value (view attribute value)
  "Return all active datoms whose ATTRIBUTE equals VALUE in VIEW."
  (view-filter-datoms
   (kairos/index/avet:avet-lookup-value (basis-view-index view :avet) attribute value)
   view))

(defun view-range-avet (view attribute v-min v-max)
  "Return all active datoms with ATTRIBUTE and values in the inclusive
[V-MIN, V-MAX] in VIEW. The predicate-pushdown path: a comparison
predicate on a scan's value variable becomes this range scan, which
skips every datom outside the range instead of filtering after the
join."
  (view-filter-datoms
   (kairos/index/avet:avet-range (basis-view-index view :avet)
                                 attribute v-min v-max)
   view))

(defun view-lookup-ref (view entity-id)
  "Return all active datoms referencing ENTITY-ID in VIEW."
  (view-filter-datoms
   (kairos/index/vaet:vaet-lookup-ref (basis-view-index view :vaet) entity-id)
   view))

;; ── Transactor ──

(defclass transactor ()
  ((full-db  :accessor transactor-full-db :initform nil
             :documentation "Full database basis including all datoms (assertions
and retractions).  This is the internal state used for WAL replay and
time-travel views.")
   (db       :reader transactor-db :initform nil
             :documentation "Current database view (only active datoms).  This is
what callers normally see - a BASIS-VIEW with history-p=nil.")
   (wal      :initarg :wal :reader transactor-wal
             :documentation "Write-ahead log for durability.")
   (schema   :initarg :schema :reader transactor-schema
             :initform (kairos/schema:make-schema)
             :documentation "Current schema.")
   (lease    :reader transactor-lease :initform nil
             :documentation "Current leadership lease, or NIL if not leader.
A lease is a plist: (:expiry <unix-time> :holder <id> :timeout <seconds>).")
   (lease-holder-id :reader transactor-lease-holder-id
                    :initarg :lease-holder-id
                    :initform (random most-positive-fixnum)
                    :documentation "Unique identifier for this transactor instance,
used to distinguish lease holders in multi-process deployments.")
   (lock     :reader transactor-lock :initform (bt:make-lock "transactor")
             :documentation "Mutex serializing transactions (single-writer).")
   (group-commit :initarg :group-commit :reader transactor-group-commit-p
                 :initform t
                 :documentation "When T (the default), concurrent TRANSACT
submissions are group-committed: one leader thread appends every
pending transaction to the WAL and fsyncs once for the whole batch, so
N concurrent transactions pay one disk flush instead of N. Set NIL
for the original one-transaction-one-fsync path (TRANSACT-DIRECT).")
   (batch-lock :reader transactor-batch-lock
               :initform (bt:make-lock "transactor-batch")
               :documentation "Mutex guarding the group-commit submission
queue and the leader flag. It is never held while the transactor lock
is held, so the two locks cannot deadlock.")
   (batch-cond :reader transactor-batch-cond
               :initform (bt:make-condition-variable)
               :documentation "Broadcast when pending transactions complete
or the group-commit leader stands down.")
   (pending   :accessor transactor-pending :initform nil
              :documentation "Submitted transactions awaiting group commit,
oldest first.")
   (leader    :accessor transactor-leader :initform nil
              :documentation "T while some thread is acting as the
group-commit leader. Set and cleared under the batch lock.")
   (next-entity-id :accessor transactor-next-entity-id :initform 1
     :documentation "The next entity id TEMPID allocation hands out.
Monotonic under the transactor lock; seeded above the highest id
replayed from the WAL at startup. Callers mixing hand-picked ids
above the counter with tempids in one database must seed the counter
themselves (TRANSACTOR-NEXT-ENTITY-ID is setf-able).")
   (tx-listeners :accessor transactor-tx-listeners :initform nil
     :documentation "Transaction report listeners: functions called
with (TX-ID DATOMS VIEW) after each committed transaction, outside
every lock. Managed by ADD-TX-LISTENER and REMOVE-TX-LISTENER.")
   (listener-lock :reader transactor-listener-lock
                  :initform (bt:make-lock "tx-listeners")
                  :documentation "Mutex guarding TX-LISTENERS. Never
held while calling a listener."))
  (:documentation
   "The transactor: the only component that accepts writes.

The transactor serializes transactions, appends them to the WAL,
applies them to the four indexes, and publishes the new database
basis.  Peers read from the published basis; they never write.

Internally, the transactor stores a FULL basis (all datoms including
retractions) and publishes a BASIS-VIEW that filters to only active
datoms.  DB-HISTORY exposes the full basis; DB-AS-OF and DB-SINCE
create filtered views.

In a multi-process deployment, only one transactor holds the lease at
a time.  ACQUIRE-LEASE and RELEASE-LEASE manage leadership; if the
lease expires, another transactor can take over and recover from the
WAL."))

(defun make-transactor (&key wal schema (group-commit t))
  "Create a new TRANSACTOR with the given WAL and SCHEMA.
On creation, the transactor reads the WAL and replays all committed
transactions to rebuild the in-memory indexes.

GROUP-COMMIT (default T) batches concurrent submissions so the whole
batch pays a single WAL fsync; NIL keeps the original per-transaction
fsync path."
  (let ((tx (make-instance 'transactor :wal wal
                                       :schema (or schema (kairos/schema:make-schema))
                                       :group-commit group-commit)))
    (setf (slot-value tx 'full-db) (make-basis :schema (transactor-schema tx)))
    (setf (slot-value tx 'db) (make-basis-view (transactor-full-db tx)))
    (when wal
      (replay-wal tx))
    tx))

(defun replay-wal (transactor)
  "Read the WAL and replay all transactions into the indexes."
  (let ((records (kairos/storage/wal:wal-read (transactor-wal transactor))))
    (when records
      (let ((basis (transactor-full-db transactor)))
        (dolist (record records)
          (setf basis (apply-transaction basis
                                         (kairos/storage/wal:tx-record-datoms record)
                                         (kairos/storage/wal:tx-record-id record))))
        (setf (slot-value transactor 'full-db) basis)
        (setf (slot-value transactor 'db) (make-basis-view basis))
        ;; Seed tempid allocation above everything replayed.
        (dolist (record records)
          (map nil (lambda (d)
                     (when (> (kairos/datom:datom-e d)
                              (transactor-next-entity-id transactor))
                       (setf (transactor-next-entity-id transactor)
                             (kairos/datom:datom-e d))))
               (kairos/storage/wal:tx-record-datoms record))
        (incf (transactor-next-entity-id transactor)))))))

(defun apply-transaction (basis datoms tx-id)
  "Apply DATOMS (a list or vector of DATOMs) to BASIS, returning a new
basis.  Each datom's TX slot is set to TX-ID.  Both assertions and
retractions are INSERTED into all four indexes - retractions are not
removed, they are recorded with added-p=nil so that time-travel views
can reconstruct past states.

For :card-one attributes, asserting a new value automatically generates
implicit retractions for the previous value.

Uses bulk-insert to insert all datoms into each index in a single
sorted pass, avoiding the per-datom array copying that single inserts
incur."
  (let ((eavt (basis-index basis :eavt))
        (aevt (basis-index basis :aevt))
        (avet (basis-index basis :avet))
        (vaet (basis-index basis :vaet))
        (schema (basis-schema basis))
        (all-datoms '()))
    ;; First pass: detect implicit retractions and stamp tx-id
    (map nil (lambda (d)
               (when (kairos/datom:datom-added-p d)
                 ;; For :card-one attributes, find and retract existing values
                 (let ((attr (kairos/schema:schema-attribute
                              schema (kairos/datom:datom-a d))))
                   (when (and attr (eq (kairos/schema:attribute-cardinality attr)
                                       kairos/schema:+card-one+))
                     ;; Find existing assertions for this (e, a) that are still active
                     (let ((existing (kairos/index/eavt:eavt-search
                                      eavt (kairos/datom:datom-e d)
                                      (kairos/datom:datom-a d))))
                       (dolist (old existing)
                         (when (and (kairos/datom:datom-added-p old)
                                    (not (equalp (kairos/datom:datom-v old)
                                                 (kairos/datom:datom-v d))))
                           ;; Create implicit retraction for the old value
                           (let ((retraction (kairos/datom:make-datom
                                              (kairos/datom:datom-e old)
                                              (kairos/datom:datom-a old)
                                              (kairos/datom:datom-v old)
                                              tx-id nil)))
                             (push retraction all-datoms))))))))
               ;; Stamp every datom (assertion or retraction) with the tx-id
               (setf (kairos/datom:datom-tx d) tx-id)
               (push d all-datoms))
         datoms)
    ;; Bulk-insert all datoms (assertions + implicit retractions) into each index
    (let ((all (nreverse all-datoms)))
      (setf eavt (kairos/index/eavt:eavt-bulk-insert eavt all)
            aevt (kairos/index/aevt:aevt-bulk-insert aevt all)
            avet (kairos/index/avet:avet-bulk-insert avet all)
            vaet (kairos/index/vaet:vaet-bulk-insert vaet all))
      ;; Fold over ALL, never ALL-DATOMS: NREVERSE reuses the list
      ;; cells, so the original binding is undefined afterwards
      ;; (typically the one-element tail).
      (make-basis :tx-id tx-id
                  :indexes (list :eavt eavt :aevt aevt :avet avet :vaet vaet)
                  :schema (basis-schema basis)
                  :stats (fold-into-stats (basis-stats basis) all)
                  :fulltext (fold-into-fulltext (basis-fulltext basis)
                                                all)))))

(defun fold-into-stats (stats datoms)
  "Return a new stats table with DATOMS folded into STATS, which is
left untouched (bases are immutable; the copy is O(attributes)).
Assertions update the count and the min/max range; retractions only
decrement the count, leaving the range as a monotone approximation."
  (let ((copy (make-hash-table :test 'eq)))
    (maphash (lambda (attr entry) (setf (gethash attr copy) entry)) stats)
    (map nil
         (lambda (d)
           (let* ((attr (kairos/datom:datom-a d))
                  (entry (or (gethash attr copy) '(:count 0)))
                  (v (kairos/datom:datom-v d)))
             (if (kairos/datom:datom-added-p d)
                 (let ((count (1+ (getf entry :count 0)))
                       (min (getf entry :min))
                       (max (getf entry :max)))
                   ;; Ranges only for value types that compare within
                   ;; themselves; an attribute's values share one schema
                   ;; type, so the range never mixes types.
                   (cond ((numberp v)
                          (setf min (if (numberp min) (min min v) v)
                                max (if (numberp max) (max max v) v)))
                         ((stringp v)
                          (setf min (if (stringp min) (if (string< min v) min v) v)
                                max (if (stringp max) (if (string> max v) max v) v))))
                   (setf (gethash attr copy)
                         (list :count count :min min :max max)))
                 (setf (gethash attr copy)
                       (list :count (max 0 (1- (getf entry :count 0)))
                             :min (getf entry :min)
                             :max (getf entry :max))))))
         datoms)
    copy))

(defun view-pull (view e &optional (pattern :*))
  "The Pull API: E's attributes as a plist, shaped by PATTERN.

PATTERN is :* (every attribute, flat; a one-element list (:*) is the
same thing, for nesting) or a list of specs:
  attribute              - include its value (bare for :card-one)
  (attribute . sub)      - follow each ref value, recursively pulling
                           sub
  :ns/_attr              - reverse ref: the entities referencing E,
                           pulled with :* each
Works on any view: an as-of pull returns the data as it stood then."
  (labels ((attr-values (e attr)
           (mapcar #'kairos/datom:datom-v
                   (remove-if-not #'kairos/datom:datom-added-p
                                  (kairos/transactor:view-search-eavt
                                   view e attr))))
         (attr-value-one (e attr)
           ;; Card-one attributes pull the bare value; card-many and
           ;; unregistered attributes pull the list.
           (let ((values (attr-values e attr)))
             (if (and (rest values)
                      (let ((attr-obj
                             (kairos/schema:schema-attribute
                              (basis-schema (basis-view-source view)) attr)))
                        (or (null attr-obj)
                            (not (eq (kairos/schema:attribute-cardinality attr-obj)
                                     kairos/schema:+card-one+)))))
                 values
                 (first values)))))
    (cond
      ((or (eq pattern :*) (equal pattern '(:*)))
       (loop for d in (kairos/transactor:view-lookup-entity view e)
             when (kairos/datom:datom-added-p d)
               collect (kairos/datom:datom-a d)
               and collect (kairos/datom:datom-v d)))
      (t
       (loop for spec in pattern
             append (cond
                      ((and (atom spec) (reverse-ref-spec-p spec))
                       (let* ((forward (reverse-ref-attr spec))
                              (referring
                                (remove-duplicates
                                 (mapcar #'kairos/datom:datom-e
                                         (remove-if-not
                                          (lambda (d)
                                            (and (eq (kairos/datom:datom-a d)
                                                     forward)
                                                 (= (kairos/datom:datom-v d) e)
                                                 (kairos/datom:datom-added-p d)))
                                          (kairos/transactor:view-lookup-ref
                                           view e)))
                                 :test #'=)))
                         (list spec
                               (mapcar (lambda (re) (view-pull view re :*))
                                       referring))))
                      ((atom spec)
                       (list spec (attr-value-one e spec)))
                      (t
                       (list (first spec)
                             (mapcar (lambda (ref-e)
                                       (view-pull view ref-e (rest spec)))
                                     (attr-values e (first spec)))))))))))

(defun tokenize-string (s)
  "Lowercase words of S: split on non-alphanumeric characters."
  (remove "" (loop with start = nil
                   for i from 0 to (length s)
                   for ch = (if (< i (length s))
                                (char-downcase (char s i))
                                #\Space)
                   when (and start (not (alphanumericp ch)))
                     collect (string-downcase (subseq s start i))
                     and do (setf start nil)
                   when (and (null start) (alphanumericp ch))
                     do (setf start i))))

(defun fold-into-fulltext (index datoms)
  "Return a new full-text index with DATOMS folded into INDEX (left
untouched): assertions add (attribute, word, entity) counts for
string values; retractions decrement and drop zero entries.
Attribute to word to entity to count, outer level copied per
transaction, word tables copied only for touched attributes."
  (let ((copy (make-hash-table :test 'eq)))
    (maphash (lambda (attr words) (setf (gethash attr copy) words))
             index)
    (flet ((touch (attr)
             (or (gethash attr copy)
                 (let ((fresh (make-hash-table :test 'equal)))
                   (setf (gethash attr copy) fresh)
                   fresh))))
      (map nil
           (lambda (d)
             (let ((attr (kairos/datom:datom-a d))
                   (v (kairos/datom:datom-v d)))
               (when (stringp v)
                 (let ((words (touch attr)))
                   (dolist (word (tokenize-string v))
                     (let ((entities (or (gethash word words)
                                         (let ((fresh
                                                 (make-hash-table :test 'eq)))
                                           (setf (gethash word words) fresh)
                                           fresh)))
                           (e (kairos/datom:datom-e d)))
                       (if (kairos/datom:datom-added-p d)
                           (incf (gethash e entities 0))
                           (let ((n (1- (gethash e entities 0))))
                             (if (plusp n)
                                 (setf (gethash e entities) n)
                                 (remhash e entities))))))))))
           datoms))
    ;; Drop empty word tables.
    (maphash (lambda (attr words)
               (when (zerop (hash-table-count words))
                 (remhash attr copy)))
             copy)
    copy))

(defun fulltext-token-entities (index token attribute)
  "The entities whose ATTRIBUTE (every attribute when NIL) values
contain TOKEN, from the full-text INDEX."
  (let ((matches '()))
    (flet ((scan-attr (attr)
             (let ((words-table (gethash attr index)))
               (when words-table
                 (let ((entities (gethash token words-table)))
                   (when entities
                     (maphash (lambda (e n)
                                (when (plusp n) (push e matches)))
                              entities)))))))
      (if attribute
          (scan-attr attribute)
          (maphash (lambda (attr _) (declare (ignore _)) (scan-attr attr))
                   index)))
    matches))

(defun fulltext-search (view words &key (attribute nil))
  "Entities whose ATTRIBUTE value (any indexed attribute when NIL)
contains every word in WORDS (a string or list, tokenized like the
index). Works on any view: the index nominates candidates, then each
candidate is confirmed against the datoms VISIBLE in the view, so an
as-of search finds only the words asserted by then (the index itself
carries no transaction ids)."
  (let* ((index (basis-fulltext
                (if (typep view 'basis-view)
                    (basis-view-source view)
                    view)))
         (text (if (listp words)
                   (format nil "~{~A~^ ~}" words)
                   words))
         (tokens (tokenize-string text)))
    (when tokens
      (remove-if-not
       (lambda (e)
         (let ((visible-words '()))
           (dolist (d (kairos/transactor:view-lookup-entity view e))
             (when (and (kairos/datom:datom-added-p d)
                        (stringp (kairos/datom:datom-v d))
                        (or (null attribute)
                            (eq (kairos/datom:datom-a d) attribute)))
               (setf visible-words
                     (append visible-words
                             (tokenize-string
                              (kairos/datom:datom-v d))))))
           (every (lambda (token) (member token visible-words :test #'equal))
                  tokens)))
       (reduce (lambda (a b) (intersection a b :test #'eql))
               (mapcar (lambda (token)
                         (fulltext-token-entities index token attribute))
                       tokens))))))

(defun tempid-p (x)
  "Whether X is a temporary entity id: a string, keyword, or symbol
standing in for an entity the transactor will allocate. Datomic's
tempid idiom: hand the placeholder to MAKE-DATOM and let TRANSACT
resolve it, returning the mapping as its second value."
  (or (stringp x) (keywordp x) (symbolp x)))

(defun resolve-tempids (transactor datoms)
  "Allocate real entity ids for every tempid in DATOMS (a list or
vector), rewriting both entity positions and :db.type/ref VALUES that
name a tempid. Returns the new datom list and an alist of
(tempid . allocated-id). Runs under the transactor lock: the
allocation counter is monotonic and call-ordered."
  (let ((map '())
        (resolved (copy-seq datoms)))
    (flet ((resolve-one (x)
             (or (cdr (assoc x map :test #'equal))
                 (let ((id (transactor-next-entity-id transactor)))
                   (setf (transactor-next-entity-id transactor) (1+ id))
                   (push (cons x id) map)
                   id))))
      ;; Pass 1: entity positions.
      (setf resolved
            (map 'list
                 (lambda (d)
                   (if (tempid-p (kairos/datom:datom-e d))
                       (kairos/datom:make-datom
                         (resolve-one (kairos/datom:datom-e d))
                         (kairos/datom:datom-a d)
                         (kairos/datom:datom-v d)
                         (kairos/datom:datom-tx d)
                         (kairos/datom:datom-added-p d))
                       d))
                 resolved))
      ;; Pass 2: ref values naming a tempid (or any placeholder on a
      ;; ref-typed attribute: the Datomic rule).
      (setf resolved
            (map 'list
                 (lambda (d)
                   (let ((attr (kairos/schema:schema-attribute
                                (basis-schema (transactor-full-db transactor))
                                (kairos/datom:datom-a d))))
                     (if (and attr
                              (tempid-p (kairos/datom:datom-v d))
                              (eq (kairos/schema:attribute-type attr)
                                  kairos/schema:+type-ref+))
                         (kairos/datom:make-datom
                           (kairos/datom:datom-e d)
                           (kairos/datom:datom-a d)
                           (resolve-one (kairos/datom:datom-v d))
                           (kairos/datom:datom-tx d)
                           (kairos/datom:datom-added-p d))
                         d)))
                 resolved)))
    (values resolved map)))

(defun add-tx-listener (transactor function)
  "Call FUNCTION with (TX-ID DATOMS VIEW) after every committed
transaction, outside every lock: reactive applications, cache
invalidation, audit trails. Listener errors are contained: they
print and never break the commit. Returns FUNCTION."
  (bt:with-lock-held ((transactor-listener-lock transactor))
    (pushnew function (transactor-tx-listeners transactor))
    function))

(defun remove-tx-listener (transactor function)
  "Remove FUNCTION from TRANSACTOR's transaction listeners."
  (bt:with-lock-held ((transactor-listener-lock transactor))
    (setf (transactor-tx-listeners transactor)
          (delete function (transactor-tx-listeners transactor)
                  :test #'eq)))
  transactor)

(defun fire-tx-listeners (transactor tx-id datoms view)
  "Fire every listener with (TX-ID DATOMS VIEW). Called outside the
transactor lock and the batch lock; a listener error prints and
never propagates."
  (let ((listeners (bt:with-lock-held ((transactor-listener-lock transactor))
                     (copy-list (transactor-tx-listeners transactor)))))
    (dolist (listener listeners)
      (handler-case
          (funcall listener tx-id datoms view)
        (error (e)
          (format t "~&; Kairos: tx listener error: ~A~%" e))))))

(defun validate-datoms (datoms schema)
  "Validate DATOMS (a list or vector) against SCHEMA.
Returns T if all datoms conform.  Signals UNKNOWN-ATTRIBUTE for
unregistered attributes, TYPE-MISMATCH for type violations."
  (map nil
       (lambda (d)
         (let ((attr (kairos/schema:schema-attribute schema (kairos/datom:datom-a d))))
           (unless attr
             (kairos/conditions:signal-unknown-attribute (kairos/datom:datom-a d))
             (return-from validate-datoms nil))
           (unless (or (kairos/schema:value-conforms-p attr (kairos/datom:datom-v d))
                       ;; A tempid as a ref value conforms: the
                       ;; transactor resolves it at commit.
                       (and (tempid-p (kairos/datom:datom-v d))
                            (eq (kairos/schema:attribute-type attr)
                                kairos/schema:+type-ref+)))
             (kairos/conditions:signal-type-mismatch
              (kairos/datom:datom-a d)
              (kairos/datom:datom-v d)
              (getf kairos/schema:*type-db* (kairos/schema:attribute-type attr))))))
       datoms)
  t)

(defstruct pending-tx
  "A submitted transaction awaiting group commit.
DONE flips when the transaction has committed (RESULT holds its
published view, TEMPIDS its resolved tempid map) or failed (ERROR
holds the condition to re-signal)."
  datoms
  (done nil)
  (result nil)
  (tempids nil)
  (error nil))

(defun transact (transactor datoms)
  "Apply DATOMS (a sequence of DATOMs) as a single atomic transaction.

The transaction is:
  1. Validated against the schema (type checking, cardinality), in
     the submitting thread, so schema conditions and their restarts
     are interactive in the caller's dynamic context.
  2. Appended to the WAL and made durable.
  3. Applied to all four indexes.
  4. Published as the new database basis.

With group commit enabled (the default), concurrent submissions
batch: one leader thread appends every pending transaction to the
WAL and performs a single fsync for the whole batch. Each submitter
still waits for its own durability, its own transaction id, and the
basis view of its own transaction, exactly as in the direct path;
only the fsync is shared. A schema change racing inside a batch is
caught by re-validation in the leader and delivered to the
submitter as an ordinary error.

Returns the basis view of the committed transaction."
  (if (transactor-group-commit-p transactor)
      (group-transact transactor datoms)
      (transact-direct transactor datoms)))

(defun transact-direct (transactor datoms)
  "Apply DATOMS as one transaction, fsyncing the WAL per transaction.
The original single-writer path; used when group commit is disabled."
  (bt:with-lock-held ((transactor-lock transactor))
    (let ((full-basis (transactor-full-db transactor)))
      ;; 1. Validate against schema (tempids conform)
      (validate-datoms datoms (basis-schema full-basis))
      ;; 2. Resolve tempids under the lock: monotonic allocation.
      (multiple-value-bind (datoms tempids)
          (resolve-tempids transactor datoms)
        ;; 3. Append to WAL
        (let ((tx-id (when (transactor-wal transactor)
                       (kairos/storage/wal:tx-record-id
                        (kairos/storage/wal:wal-append (transactor-wal transactor) datoms)))))
          ;; If no WAL (in-memory), generate a monotonic id
          (unless tx-id
            (setf tx-id (1+ (basis-tx-id full-basis))))
          ;; 4. Apply to indexes (inserts both assertions and retractions)
          (let ((new-full-basis (apply-transaction full-basis datoms tx-id)))
            ;; 5. Publish: store full basis and create current view
            (setf (slot-value transactor 'full-db) new-full-basis)
            (let ((view (make-basis-view new-full-basis)))
              (setf (slot-value transactor 'db) view)
              (fire-tx-listeners transactor tx-id datoms view)
              (values view tempids))))))))

(defun group-transact (transactor datoms)
  "Submit DATOMS to the group-commit machinery and wait for commit."
  (let ((pending (make-pending-tx :datoms datoms)))
    ;; 1. Validate in the caller's thread, with the caller's restarts.
    (validate-datoms datoms
                     (basis-schema (transactor-full-db transactor)))
    ;; 2. Enqueue, oldest first.
    (bt:with-lock-held ((transactor-batch-lock transactor))
      (setf (transactor-pending transactor)
            (append (transactor-pending transactor) (list pending))))
    ;; 3. Become the leader if there is none.
    (when (bt:with-lock-held ((transactor-batch-lock transactor))
            (cond ((transactor-leader transactor) nil)
                  (t (setf (transactor-leader transactor) t))))
      (unwind-protect
           (leader-loop transactor)
        ;; Abnormal-exit cleanup: if leadership is still ours, stand
        ;; down and fail everything not yet completed so no waiter
        ;; hangs. Committed transactions are already done and durable.
        (bt:with-lock-held ((transactor-batch-lock transactor))
          (when (transactor-leader transactor)
            (setf (transactor-leader transactor) nil)
            (dolist (p (transactor-pending transactor))
              (unless (pending-tx-done p)
                (setf (pending-tx-error p)
                      (make-condition 'error
                                      :format-control "group commit leader exited")
                      (pending-tx-done p) t)
                (bt:condition-notify (transactor-batch-cond transactor))))
            (setf (transactor-pending transactor) nil)))))
    ;; 4. Wait for completion.
    (bt:with-lock-held ((transactor-batch-lock transactor))
      (loop until (pending-tx-done pending)
            do (bt:condition-wait (transactor-batch-cond transactor)
                                  (transactor-batch-lock transactor))))
    ;; 5. Deliver the result, or re-signal the failure here.
    (if (pending-tx-error pending)
        (error (pending-tx-error pending))
        (values (pending-tx-result pending)
                (pending-tx-tempids pending)))))

(defun leader-loop (transactor)
  "Commit pending transactions until the queue drains, then stand down.
Entered by the submitter that took leadership; holds no locks. The
stand-down check and every enqueue run under the batch lock, so a
transaction enqueued during a commit is always picked up by the next
loop iteration (or by its own submitter, after leadership is
released): there is no lost-wakeup window."
  (loop
    (let ((batch (bt:with-lock-held ((transactor-batch-lock transactor))
                  (prog1 (nreverse (transactor-pending transactor))
                    (setf (transactor-pending transactor) nil)))))
      (when batch
        (commit-pending-batch transactor batch))
      (bt:with-lock-held ((transactor-batch-lock transactor))
        (when (null (transactor-pending transactor))
          (setf (transactor-leader transactor) nil)
          (return-from leader-loop))))))

(defun notify-pending-done (transactor pending)
  "Mark PENDING done and wake one waiter. Callers hold the batch lock
and issue one notify per completed pending: bordeaux-threads has no
condition broadcast, but back-to-back notifies under a lock move
distinct waiters off the condition queue, so one notify per completed
pending wakes every interested submitter."
  (setf (pending-tx-done pending) t)
  (bt:condition-notify (transactor-batch-cond transactor)))

(defun commit-one-pending (transactor pending)
  "Commit one PENDING under the transactor lock: re-validate, resolve
tempids, append to the WAL without syncing, apply, publish the basis,
and record the listener report in REPORTS (lexically bound by
COMMIT-PENDING-BATCH). Returns the report, or signals."
  (let* ((full-basis (transactor-full-db transactor))
         (datoms (pending-tx-datoms pending)))
    (validate-datoms datoms (basis-schema full-basis))
    ;; Tempids resolve under the transactor lock: the allocation
    ;; counter is monotonic and call-ordered within the batch.
    (multiple-value-bind (datoms tempids)
        (resolve-tempids transactor datoms)
      (setf (pending-tx-tempids pending) tempids)
      (let ((tx-id (if (transactor-wal transactor)
                       (kairos/storage/wal:tx-record-id
                        (kairos/storage/wal:wal-append
                         (transactor-wal transactor) datoms :sync-p nil))
                       (1+ (basis-tx-id full-basis)))))
        (let* ((new-full-basis (apply-transaction full-basis datoms tx-id))
               (view (make-basis-view new-full-basis)))
          ;; Publish: full-db AND the current view, exactly as
          ;; TRANSACT-DIRECT does, so peers syncing through
          ;; TRANSACTOR-DB see this transaction and not a stale
          ;; basis. Each submitter's own result is the view of its
          ;; own transaction.
          (setf (slot-value transactor 'full-db) new-full-basis)
          (setf (slot-value transactor 'db) view)
          (setf (pending-tx-result pending) view)
          (list tx-id datoms view))))))

(defun commit-pending-batch (transactor batch)
  "Commit BATCH (a list of PENDING-TX) as one group.

Under the transactor lock each transaction is re-validated against
the basis at its commit position (a schema change earlier in the
batch may have invalidated it), its tempids are resolved, and it is
appended to the WAL WITHOUT syncing; one WAL-SYNC then makes every
record in the batch durable at once. Tx listeners fire outside the
transactor lock after the sync; waiters are marked done and woken
under the batch lock, one notify per completed pending."
  (let ((reports '()))
    (handler-case
        (bt:with-lock-held ((transactor-lock transactor))
          (dolist (pending batch)
            (handler-case
                (push (commit-one-pending transactor pending) reports)
              (error (e)
                (setf (pending-tx-error pending) e))))
          ;; One fsync for the whole batch. Every waiter below
          ;; returns only after its record is durable.
          (when (transactor-wal transactor)
            (kairos/storage/wal:wal-sync (transactor-wal transactor))))
      ;; Catastrophic path (e.g. WAL write failure): fail every
      ;; pending that has neither a result nor an error, so waiters
      ;; wake.
      (error (e)
        (dolist (pending batch)
          (unless (or (pending-tx-result pending)
                      (pending-tx-error pending))
            (setf (pending-tx-error pending) e)))))
    ;; Fire the tx listeners outside the transactor lock: user code
    ;; must never deadlock the writer, and a listener error must
    ;; never break the commit.
    (dolist (report (nreverse reports))
      (apply #'fire-tx-listeners transactor report))
    ;; Mark done and wake the waiters (outside the transactor lock).
    ;; One notify per completed pending, under the batch lock.
    (bt:with-lock-held ((transactor-batch-lock transactor))
      (dolist (pending batch)
        (notify-pending-done transactor pending))))
  batch)

(defun current-time-ms ()
  "Return current time in milliseconds (for lease expiry calculations)."
  (floor (* (get-internal-real-time)
            (/ 1000 internal-time-units-per-second))))

(defun transactor-leader-p (transactor)
  "Return T if TRANSACTOR currently holds a valid (non-expired) leadership lease."
  (bt:with-lock-held ((transactor-lock transactor))
    (let ((lease (transactor-lease transactor)))
      (and lease
           (<= (current-time-ms) (getf lease :expiry))
           (eq (getf lease :holder) (transactor-lease-holder-id transactor))))))

(defun lease-expired-p (transactor)
  "Return T if the current lease has expired (if any)."
  (let ((lease (transactor-lease transactor)))
    (and lease (> (current-time-ms) (getf lease :expiry)))))

(defun lease-remaining (transactor)
  "Return the number of seconds remaining on the current lease, or 0
if no lease or it has expired."
  (let ((lease (transactor-lease transactor)))
    (if lease
        (max 0 (/ (- (getf lease :expiry) (current-time-ms)) 1000.0))
        0)))

(defun acquire-lease (transactor &key (timeout 30))
  "Attempt to acquire the leadership lease for TRANSACTOR.
TIMEOUT is the lease duration in seconds.  Returns T if the lease was
acquired (either freshly or by renewal), NIL if another transactor
holds a valid (non-expired) lease.

If the existing lease has expired, this function takes over the lease
(lease expiry and takeover).  After takeover, the transactor replays
the WAL to recover any transactions committed by the previous holder
that may not have been visible."
  (bt:with-lock-held ((transactor-lock transactor))
    (let ((current (transactor-lease transactor))
          (now (current-time-ms))
          (expiry-ms (floor (* timeout 1000))))
      (cond
        ;; No current lease - acquire it
        ((null current)
         (setf (slot-value transactor 'lease)
               (list :expiry (+ now expiry-ms)
                     :holder (transactor-lease-holder-id transactor)
                     :timeout timeout))
         t)
        ;; We already hold the lease - extend it
        ((eq (getf current :holder) (transactor-lease-holder-id transactor))
         (setf (slot-value transactor 'lease)
               (list :expiry (+ now expiry-ms)
                     :holder (transactor-lease-holder-id transactor)
                     :timeout timeout))
         t)
        ;; Another holder, but lease has expired - take over
        ((> now (getf current :expiry))
         ;; Recover from WAL before taking over
         (when (transactor-wal transactor)
           (replay-wal transactor))
         (setf (slot-value transactor 'lease)
               (list :expiry (+ now expiry-ms)
                     :holder (transactor-lease-holder-id transactor)
                     :timeout timeout))
         t)
        ;; Another holder with valid lease - fail
        (t nil)))))

(defun release-lease (transactor)
  "Release the leadership lease held by TRANSACTOR, if any."
  (bt:with-lock-held ((transactor-lock transactor))
    (setf (slot-value transactor 'lease) nil)))

(defun renew-lease (transactor)
  "Renew the leadership lease for TRANSACTOR if it currently holds it.
Returns T if renewed, NIL if the transactor doesn't hold the lease."
  (bt:with-lock-held ((transactor-lock transactor))
    (let ((current (transactor-lease transactor)))
      (when (and current
                 (eq (getf current :holder) (transactor-lease-holder-id transactor)))
        (setf (slot-value transactor 'lease)
              (list :expiry (+ (current-time-ms) (floor (* (getf current :timeout) 1000)))
                    :holder (transactor-lease-holder-id transactor)
                    :timeout (getf current :timeout)))
        t))))

(defun lease-holder (transactor)
  "Return the holder ID of the current lease, or NIL if no lease."
  (let ((lease (transactor-lease transactor)))
    (when lease
      (getf lease :holder))))

;; ── WITH-TRANSACTION macro ──

(defvar *transactor* nil
  "The current transactor, bound dynamically by WITH-DB or
WITH-TRANSACTION.  Functions that need the transactor use this as the
default when no explicit argument is given.")

(defvar *transaction-datoms* nil
  "Accumulates datoms asserted or retracted within the current
WITH-TRANSACTION body.")

(defun tx-assert (e a v)
  "Assert a datom within the current transaction.
Collects the datom into *TRANSACTION-DATOMS* for atomic commit."
  (push (kairos/datom:make-datom e a v 0 t) *transaction-datoms*))

(defun tx-retract (e a v)
  "Retract a datom within the current transaction."
  (push (kairos/datom:make-datom e a v 0 nil) *transaction-datoms*))

(defmacro with-transaction ((&optional (tx '*transactor*)) &body body)
  "Execute BODY within a transaction.

Datoms asserted or retracted within BODY (via TX-ASSERT / TX-RETRACT)
are collected and committed atomically when BODY returns normally.  If
BODY signals a condition, the transaction is aborted and no changes
are applied.

On TRANSACTION-CONFLICT, the RETRY-TRANSACTION restart re-executes
BODY from a fresh basis."
  (let ((tx-var (gensym "TX"))
        (datoms-var (gensym "DATOMS")))
    `(let ((,tx-var ,tx))
       (loop
         (restart-case
             (let ((*transaction-datoms* '()))
               (let ((result (progn ,@body)))
                 (let ((,datoms-var (nreverse *transaction-datoms*)))
                   (when ,datoms-var
                     (transact ,tx-var ,datoms-var)))
                 (return result)))
           (retry-transaction ()
             :report (lambda (stream)
                       (format stream "Retry the transaction from a fresh basis."))
             nil))))))

;; ── Database views ──

(defun db ()
  "Return the current database view from *TRANSACTOR*.
This is a BASIS-VIEW showing only active (non-retracted) datoms."
  (transactor-db *transactor*))

(defun db-as-of (basis tx-id)
  "Return a database view of BASIS pinned to transaction TX-ID.
The view contains only datoms asserted at or before TX-ID that were
still active (not retracted) at that point in time.  This enables
time-travel queries without copying data."
  (let ((source (if (typep basis 'basis-view)
                    (basis-view-source basis)
                    basis)))
    (make-basis-view source :tx-min 0 :tx-max tx-id :history-p nil)))

(defun db-since (basis tx-id)
  "Return a database view of BASIS containing only datoms asserted
after TX-ID.  Useful for incremental queries and change feed."
  (let ((source (if (typep basis 'basis-view)
                    (basis-view-source basis)
                    basis)))
    (make-basis-view source :tx-min (1+ tx-id) :tx-max most-positive-fixnum
                     :history-p nil)))

(defun db-history (basis)
  "Return a historical view of BASIS that includes all values ever
asserted and all retractions.  In a historical view, the same
entity/attribute may have multiple values, each tagged with its
transaction id, and retractions are visible as datoms with added-p=nil."
  (let ((source (if (typep basis 'basis-view)
                    (basis-view-source basis)
                    basis)))
    (make-basis-view source :tx-min 0 :tx-max most-positive-fixnum
                     :history-p t)))

(defun db-basis (transactor)
  "Return the current basis token of TRANSACTOR.
A basis token identifies a specific point in the database's history
and can be passed to DB-AS-OF or DB-SINCE."
  (basis-tx-id (transactor-full-db transactor)))

(defun db-latest-tx (basis)
  "Return the transaction id of the most recent transaction in BASIS."
  (if (typep basis 'basis-view)
      (basis-view-tx-id basis)
      (basis-tx-id basis)))

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'basis-tx-id 'function)
      "Return the transaction id of BASIS - the latest transaction included in this basis.")

(setf (documentation 'basis-schema 'function)
      "Return the SCHEMA object associated with BASIS.")

(setf (documentation 'basis-indexes 'function)
      "Return the hash table of index objects (EAVT, AEVT, AVET, VAET) in BASIS.")

(setf (documentation 'basis-view-source 'function)
      "Return the source BASIS that a BASIS-VIEW is derived from.")

(setf (documentation 'basis-view-tx-min 'function)
      "Return the minimum transaction id visible in a BASIS-VIEW (inclusive), or NIL for no lower bound.")

(setf (documentation 'basis-view-tx-max 'function)
      "Return the maximum transaction id visible in a BASIS-VIEW (inclusive), or NIL for no upper bound.")

(setf (documentation 'basis-view-history-p 'function)
      "Return T if a BASIS-VIEW includes historical (retracted) datoms, NIL if only current datoms.")

(setf (documentation 'transactor-db 'function)
      "Return the current published database BASIS of TRANSACTOR (the latest committed state).")

(setf (documentation 'transactor-wal 'function)
      "Return the write-ahead log of TRANSACTOR, or NIL if none.")

(setf (documentation 'transactor-schema 'function)
      "Return the SCHEMA of TRANSACTOR.")

(setf (documentation 'transactor-full-db 'function)
      "Return the full internal BASIS of TRANSACTOR (including uncommitted state).")

(setf (documentation 'transactor-lease 'function)
      "Return the current lease object of TRANSACTOR, or NIL if none held.")

(setf (documentation 'transactor-lease-holder-id 'function)
      "Return the unique identifier of TRANSACTOR used to distinguish lease holders.")

;; ── Pull API ──

(defun reverse-ref-attr (spec)
  "The forward attribute named by the reverse-ref spec :ns/_attr."
  (let* ((name (symbol-name spec))
         (pos (position #\/ name)))
    (find-symbol (concatenate 'string
                               (subseq name 0 (1+ pos))
                               (subseq name (+ pos 2)))
                 (symbol-package spec))))

(defun reverse-ref-spec-p (spec)
  "Whether SPEC is a reverse-ref spec: a symbol whose name carries
an underscore immediately after its namespace slash."
  (let* ((name (symbol-name spec))
         (pos (position #\/ name)))
    (and pos (< (1+ pos) (length name))
         (char= (char name (1+ pos)) #\_))))

