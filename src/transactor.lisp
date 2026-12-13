;;;; src/transactor.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; The transactor: single-writer, append-only, durable.

(in-package #:kairos/transactor)

;; ── Basis ──

(defclass basis ()
  ((tx-id     :reader basis-tx-id :initarg :tx-id :initform 0
              :documentation "Transaction id of the last committed transaction.")
   (times     :reader basis-times :initarg :times :initform nil
              :documentation "Known suffix of Unix milliseconds, newest first. Shared by successive bases.")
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
              :documentation "Historical full-text candidates by attribute and word.")
   (stats     :reader basis-stats :initarg :stats
              :initform (make-hash-table :test 'eq)
              :documentation "Per-attribute statistics for the planner:
an eq hash of attribute name to a plist (:count n :min x :max y).
COUNT tracks active assertions; MIN and MAX are the extremes seen
(numbers or strings; other value types carry no range). Retractions
decrement the count; the range is a monotone approximation, good
enough for estimation, never used to exclude results."))
  (:documentation
   "A database basis: an immutable snapshot of the database at a specific
transaction.  The transactor publishes a new basis after each committed
transaction; peers read from the latest published basis.

A basis is identified by its TX-ID and contains the four indexes, the
schema, and the per-attribute statistics as of that transaction.  The
indexes contain ALL datoms - both assertions (added-p=t) and
retractions (added-p=nil) - so that time-travel views can be
constructed without copying data."))

(defun make-basis (&key tx-id indexes schema stats fulltext times)
  "Create a new BASIS."
  (make-instance 'basis :tx-id (or tx-id 0) :times times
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
  "Return the last transaction visible at this view's upper bound."
  (min (basis-view-tx-max view) (basis-tx-id (basis-view-source view))))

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
         (all (kairos/index/eavt:eavt-range eavt 0 (1- (ash 1 64)))))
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
   (write-failure :accessor transactor-write-failure :initform nil
                  :documentation "Uncertain WAL outcome. Reopen before writing again.")
   (pending   :accessor transactor-pending :initform nil
              :documentation "Submitted transactions awaiting group commit,
newest first, reversed once when detached.")
   (leader    :accessor transactor-leader :initform nil
              :documentation "The submission owning the current batch, or NIL.")
   (reports :accessor transactor-reports :initform nil)
   (reporting :accessor transactor-reporting :initform nil)
   (next-entity-id :accessor transactor-next-entity-id :initform 1
     :documentation "The next entity id TEMPID allocation hands out.
Monotonic under the transactor lock, including explicit and recovered ids.")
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

ACQUIRE-LEASE and RELEASE-LEASE are local bookkeeping. An open WAL
holds a filesystem writer lock independent of these leases."))

(defun make-transactor (&key wal schema (group-commit t))
  "Create a new TRANSACTOR with the given WAL and SCHEMA.
On creation, the transactor reads the WAL and replays all committed
transactions to rebuild the in-memory indexes.

GROUP-COMMIT (default T) batches concurrent submissions so the whole
batch pays a single WAL fsync; NIL keeps the original per-transaction
fsync path."
  (let* ((schema (or schema (kairos/schema:make-schema)))
         (tx (make-instance 'transactor :wal wal
                            :schema (if wal (kairos/schema::copy-schema schema :sealed t) schema)
                            :group-commit group-commit)))
    (setf (slot-value tx 'full-db) (make-basis :schema (transactor-schema tx)))
    (setf (slot-value tx 'db) (make-basis-view (transactor-full-db tx)))
    (when wal
      (handler-case (replay-wal tx)
        (error (e) (kairos/storage/wal:wal-close wal) (error e))))
    tx))

(defun reserve-entity-ids (transactor datoms)
  "Reserve explicit ids before allocating any placeholders, regardless of order."
  (let ((next (transactor-next-entity-id transactor))
        (schema (transactor-schema transactor)))
    (map nil (lambda (d)
               (let ((e (kairos/datom:datom-e d))
                     (v (kairos/datom:datom-v d)))
                 (when (integerp e) (setf next (max next (1+ e))))
                 (when (and (integerp v) (>= v next))
                   (let ((attr (kairos/schema:schema-attribute schema (kairos/datom:datom-a d))))
                     (when (and attr (eq (kairos/schema:attribute-type attr) kairos/schema:+type-ref+))
                       (setf next (1+ v)))))))
         datoms)
    (setf (transactor-next-entity-id transactor) next)))

(defun replay-wal (transactor)
  "Read the WAL and replay all transactions into the indexes."
  (when (plusp (kairos/storage/wal::wal-checkpoint-floor (transactor-wal transactor)))
    (error "Rotated WAL requires MAKE-TRANSACTOR-WITH-CHECKPOINT."))
  (let ((records (kairos/storage/wal:wal-read (transactor-wal transactor))))
    (when records
      (let ((basis (transactor-full-db transactor))
            (identity (kairos/schema:schema-fingerprint (transactor-schema transactor))))
        (dolist (record records)
          (kairos/storage/wal:check-record-schema record identity)
          (unless (= (kairos/storage/wal:tx-record-id record) (1+ (basis-tx-id basis)))
            (error "WAL does not continue this basis. Use checkpoint recovery."))
          (reserve-entity-ids transactor (kairos/storage/wal:tx-record-datoms record))
          (setf basis (apply-transaction basis
                                         (kairos/storage/wal:tx-record-datoms record)
                                         (kairos/storage/wal:tx-record-id record)
                                         (kairos/storage/wal:tx-record-timestamp record))))
        (setf (slot-value transactor 'full-db) basis)
        (setf (slot-value transactor 'db) (make-basis-view basis))))))

(defun same-value-p (left right)
  (if (stringp left) (equal left right) (equalp left right)))

(defun transaction-changes (basis datoms tx-id)
  "Compute the net changes for each touched entity and attribute. Never
retract historical values again or store a caller-owned datom in a basis."
  (let ((view (make-basis-view basis))
        (groups (make-hash-table :test 'equal))
        (changes nil)
        (audit-only nil))
    (map nil (lambda (d)
               (push d (gethash (cons (kairos/datom:datom-e d)
                                      (kairos/datom:datom-a d)) groups)))
         datoms)
    (maphash
     (lambda (key operations)
       (let* ((e (car key)) (a (cdr key))
              (attr (kairos/schema:schema-attribute (basis-schema basis) a))
              (one (and attr (eq (kairos/schema:attribute-cardinality attr)
                                 kairos/schema:+card-one+)))
              (old (mapcar #'kairos/datom:datom-v (view-search-eavt view e a)))
              (new old)
              (retracted nil))
         (dolist (d (reverse operations))
           (let ((v (kairos/datom:datom-v d)))
             (cond ((not (kairos/datom:datom-added-p d))
                    (pushnew v retracted :test #'same-value-p)
                    (setf new (remove v new :test #'same-value-p)))
                   (one (setf new (list v)))
                   (t (pushnew v new :test #'same-value-p)))))
         ;; An explicit retraction of an absent value is still an audit
         ;; event, but it must not decrement the active count.
         (dolist (v retracted)
           (unless (or (member v old :test #'same-value-p)
                       (member v new :test #'same-value-p))
             (push (kairos/datom:make-datom e a (if (vectorp v) (copy-seq v) v) tx-id nil)
                   audit-only)))
         (dolist (v (set-difference old new :test #'same-value-p))
           (push (kairos/datom:make-datom e a v tx-id nil) changes))
         (dolist (v (set-difference new old :test #'same-value-p))
           (push (kairos/datom:make-datom e a (if (vectorp v) (copy-seq v) v) tx-id)
                 changes))))
     groups)
    (values (append audit-only changes) changes)))

(defun apply-transaction (basis datoms tx-id &optional timestamp)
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
        (vaet (basis-index basis :vaet)))
    (multiple-value-bind (all changes) (transaction-changes basis datoms tx-id)
      (make-basis :tx-id tx-id
                  :times (when timestamp
                           (cons timestamp (when (= tx-id (1+ (basis-tx-id basis)))
                                             (basis-times basis))))
                  :indexes (list :eavt (kairos/index/eavt:eavt-bulk-insert eavt all)
                                 :aevt (kairos/index/aevt:aevt-bulk-insert aevt all)
                                 :avet (kairos/index/avet:avet-bulk-insert avet all)
                                 :vaet (kairos/index/vaet:vaet-bulk-insert vaet all))
                  :schema (basis-schema basis)
                  :stats (fold-into-stats (basis-stats basis) changes)
                  :fulltext (fold-into-fulltext (basis-fulltext basis) changes)))))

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
           (let ((values (attr-values e attr))
                 (definition (kairos/schema:schema-attribute (basis-schema view) attr)))
             (if (and definition
                      (eq (kairos/schema:attribute-cardinality definition)
                          kairos/schema:+card-one+))
                 (first values)
                 values))))
    (cond
      ((or (eq pattern :*) (equal pattern '(:*)))
       (let ((attrs (loop for d in (view-lookup-entity view e)
                          when (kairos/datom:datom-added-p d)
                            collect (kairos/datom:datom-a d))))
         (view-pull view e (remove-duplicates attrs :from-end t))))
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
  "Keep historical candidates until excision. Search verifies visibility
in the requested view. Copy touched dictionaries once; posting lists
are immutable and share tails with earlier snapshots."
  (let ((copy (make-hash-table :test 'eq)))
    (maphash (lambda (attr words) (setf (gethash attr copy) words)) index)
    (map nil
         (lambda (d)
           (let ((v (kairos/datom:datom-v d))
                 (a (kairos/datom:datom-a d)))
             (when (and (stringp v) (kairos/datom:datom-added-p d))
               (when (eq (gethash a copy) (gethash a index))
                 (let ((fresh (make-hash-table :test 'equal)))
                   (when (gethash a index)
                     (maphash (lambda (word ids) (setf (gethash word fresh) ids))
                              (gethash a index)))
                   (setf (gethash a copy) fresh)))
               (dolist (word (tokenize-string v))
                 (pushnew (kairos/datom:datom-e d) (gethash word (gethash a copy)))))))
         datoms)
    copy))

(defun fulltext-token-entities (index token attribute)
  "The entities whose ATTRIBUTE (every attribute when NIL) values
contain TOKEN, from the full-text INDEX."
  (let ((matches '()))
    (flet ((scan-attr (attr)
             (let ((words-table (gethash attr index)))
               (when words-table
                 (dolist (id (gethash token words-table))
                   (push id matches))))))
      (if attribute
          (scan-attr attribute)
          (maphash (lambda (attr _) (declare (ignore _)) (scan-attr attr))
                   index)))
    (remove-duplicates matches)))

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
  (reserve-entity-ids transactor datoms)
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
  resolved
  (condition (bt:make-condition-variable))
  (done nil)
  (result nil)
  (tempids nil)
  (error nil))

(defun stage-transaction (tx pending basis)
  "Build a private candidate. Validation failures affect only this submission."
  (let ((input (pending-tx-datoms pending)))
    (validate-datoms input (basis-schema basis))
    (multiple-value-bind (datoms tempids) (resolve-tempids tx input)
      ;; Sample once for the staged basis and WAL, even in a group commit.
      (let* ((stamp (max (or (first (basis-times basis)) 0)
                         (kairos/storage/wal::get-universal-time-ms)))
             (next (apply-transaction basis datoms (1+ (basis-tx-id basis)) stamp)))
        (setf (pending-tx-resolved pending) datoms
              (pending-tx-tempids pending) tempids
              (pending-tx-result pending) (make-basis-view next))
        next))))

(defun persist-batch (tx staged)
  "After any write failure the WAL may contain an unknown prefix of STAGED.
Do not allow later commits to build on a possibly divergent in-memory state."
  (let* ((wal (transactor-wal tx))
         (identity (and wal (kairos/schema:schema-fingerprint (transactor-schema tx)))))
    (when wal
      (setf (transactor-write-failure tx) t)
      (dolist (p staged)
        (unless (= (kairos/storage/wal::wal-next-id wal)
                   (basis-tx-id (pending-tx-result p)))
          (error "WAL transaction sequence disagrees with the current basis."))
        (kairos/storage/wal:wal-append
         wal (pending-tx-resolved p) :sync-p nil :schema-id identity
         :timestamp (first (basis-times (basis-view-source (pending-tx-result p))))))
      (kairos/storage/wal:wal-sync wal)
      (setf (transactor-write-failure tx) nil))))

(defun commit-pending-batch (tx batch)
  (bt:with-lock-held ((transactor-lock tx))
    (when (transactor-write-failure tx)
      (error "Uncertain WAL outcome. Reopen the database before writing."))
    (let ((basis (transactor-full-db tx))
          (staged nil))
      (dolist (p batch)
        (handler-case
            (progn (setf basis (stage-transaction tx p basis)) (push p staged))
          (error (e) (setf (pending-tx-error p) e))))
      (when staged
        (let ((head (pending-tx-result (first staged))))
          (setf staged (nreverse staged))
          (persist-batch tx staged)
          (kairos/storage/wal::boundary :before-publish)
          (setf (transactor-full-db tx) basis
                (slot-value tx 'db) head))
        (dolist (p staged)
          (let ((id (basis-tx-id (pending-tx-result p))))
            (dolist (d (pending-tx-resolved p))
              (when (zerop (kairos/datom:datom-tx d))
                (setf (kairos/datom:datom-tx d) id)))))
        (bt:with-lock-held ((transactor-listener-lock tx))
          (when (transactor-tx-listeners tx)
            (setf (transactor-reports tx) (nconc (transactor-reports tx) staged))))))))

(defun drain-reports (tx)
  "Only one caller drains the FIFO. Reentrant transactions enqueue behind
the current report instead of recursing or waiting for their own listener."
  (bt:with-lock-held ((transactor-listener-lock tx))
    (when (transactor-reporting tx) (return-from drain-reports))
    (setf (transactor-reporting tx) t))
  (loop for p = (bt:with-lock-held ((transactor-listener-lock tx))
                  (or (pop (transactor-reports tx))
                      (setf (transactor-reporting tx) nil)))
        while p
        do (let ((view (pending-tx-result p)))
             (fire-tx-listeners tx (basis-tx-id view) (pending-tx-resolved p) view))))

(defun acquire-batch (tx pending)
  "Return the next FIFO batch to its leader, or NIL to a completed follower."
  (bt:with-lock-held ((transactor-batch-lock tx))
    (push pending (transactor-pending tx))
    (loop while (and (transactor-leader tx) (not (pending-tx-done pending)))
          do (bt:condition-wait (pending-tx-condition pending) (transactor-batch-lock tx)))
    (unless (pending-tx-done pending)
      (setf (transactor-leader tx) pending)
      (prog1 (nreverse (transactor-pending tx))
        (setf (transactor-pending tx) nil)))))

(defun finish-batch (tx batch failure)
  (bt:with-lock-held ((transactor-batch-lock tx))
    (dolist (p batch)
      (when (and failure (not (pending-tx-error p)))
        (setf (pending-tx-error p) failure))
      (setf (pending-tx-done p) t)
      (bt:condition-notify (pending-tx-condition p)))
    (setf (transactor-leader tx) nil)
    (when (transactor-pending tx)
      (bt:condition-notify (pending-tx-condition (first (transactor-pending tx)))))))

(defun transact (transactor datoms)
  "Validate and commit DATOMS. Return this transaction's view and tempid map.
Concurrent submissions may share a WAL sync, but no view is published
before that sync succeeds. On an uncertain WAL error reopen before retrying."
  (validate-datoms datoms (basis-schema (transactor-full-db transactor)))
  (let ((pending (make-pending-tx :datoms datoms)))
    (if (transactor-group-commit-p transactor)
        (let ((batch (acquire-batch transactor pending)))
          (when batch
            (let ((failure (make-condition 'simple-error :format-control "Commit interrupted")))
              (unwind-protect
                   (handler-case
                       (progn (commit-pending-batch transactor batch) (setf failure nil))
                     (error (e) (setf failure e)))
                (finish-batch transactor batch failure)))))
        (commit-pending-batch transactor (list pending)))
    (drain-reports transactor)
    (when (pending-tx-error pending) (error (pending-tx-error pending)))
    (values (pending-tx-result pending) (pending-tx-tempids pending))))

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
  (make-basis-view (basis-view-source basis) :tx-max (min tx-id (basis-tx-id basis))))

(defun db-since (basis tx-id)
  "Return a database view of BASIS containing only datoms asserted
after TX-ID.  Useful for incremental queries and change feed."
  (make-basis-view (basis-view-source basis) :tx-min (1+ tx-id) :tx-max (basis-tx-id basis)))

(defun db-history (basis)
  "Return a historical view of BASIS that includes all values ever
asserted and all retractions.  In a historical view, the same
entity/attribute may have multiple values, each tagged with its
transaction id, and retractions are visible as datoms with added-p=nil."
  (make-basis-view (basis-view-source basis) :tx-max (basis-tx-id basis) :history-p t))

(defun transaction-time (basis tx-id)
  "Unix milliseconds for TX-ID, or NIL for an unclocked or invisible transaction."
  (when (<= 1 tx-id (basis-tx-id basis))
    (let ((source (basis-view-source basis)))
      (nth (- (basis-tx-id source) tx-id) (basis-times source)))))

(defun transaction-at (basis unix-ms)
  "Last recorded transaction at or before UNIX-MS. Ties go to the higher id.
Return zero before a complete history. Never guess across missing legacy times."
  (check-type unix-ms integer)
  (let* ((source (basis-view-source basis))
         (id (basis-tx-id basis)))
    (dolist (stamp (nthcdr (- (basis-tx-id source) id) (basis-times source)))
      (when (<= stamp unix-ms) (return-from transaction-at id))
      (decf id))
    (unless (zerop id)
      (error "Time unavailable through b~D. Enter a basis number." id))
    0))

(defun db-at-time (basis unix-ms)
  "Return a snapshot pinned to the last transaction at or before UNIX-MS."
  (db-as-of basis (transaction-at basis unix-ms)))

(defun db-diff (basis from to)
  "Return two lists of active assertions added and removed between FROM and TO.
Compare facts, not assertion ids: retracting and restoring a value cancels out."
  (unless (<= 0 from to (basis-tx-id basis)) (error "Invalid comparison range."))
  (let ((old (view-scan-datoms (db-as-of basis from)))
        (new (view-scan-datoms (db-as-of basis to)))
        (prior (make-hash-table :test 'equal))
        (added nil))
    (flet ((key (d)
             (let ((v (kairos/datom:datom-v d)))
               (list (kairos/datom:datom-e d) (kairos/datom:datom-a d)
                     (if (and (vectorp v) (not (stringp v))) (cons :bytes (coerce v 'list)) v)))))
      (dolist (d old) (setf (gethash (key d) prior) t))
      (dolist (d new) (unless (remhash (key d) prior) (push d added)))
      (values (nreverse added) (loop for d in old when (gethash (key d) prior) collect d)))))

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
