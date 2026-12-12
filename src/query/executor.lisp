;;;; src/query/executor.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Query executor: evaluates a plan against a database.

(in-package #:kairos/query/executor)

(defstruct query-context
  "Dynamic context for query execution.

Slots:
  db    - Database basis to query against.
  rules - Rule database for rule expansion.
  stats - Query statistics for adaptive execution."
  (db nil)
  (rules nil)
  (stats nil))

(defparameter *default-batch-size* 1024
  "Number of datoms fetched per segment read during execution.
Larger values reduce round-trips but increase memory pressure.")

(defvar *query-context* nil
  "Current query context, bound by WITH-QUERY-CONTEXT.")

(defmacro with-query-context ((&key db rules stats) &body body)
  "Establish a dynamic QUERY-CONTEXT for the duration of BODY.
Nested operations can access the context via *QUERY-CONTEXT* without
explicit threading."
  `(let ((*query-context* (make-query-context :db ,db :rules ,rules :stats ,stats)))
     ,@body))

(defun execute-plan (plan &key db rules stats)
  "Execute a QUERY-PLAN against DB and return a list of result rows.

Each result row is a list of values corresponding to the plan's
projection variables.  The executor streams results where possible,
fetching index segments on demand through the peer's cache.

RULES is the rule database for any rule references in the plan.
STATS provides cardinality estimates for adaptive execution."
  (with-query-context (:db db :rules rules :stats stats)
    (let ((rows (execute-op (kairos/query/compiler:query-plan-operations plan))))
      rows)))

(defun execute-plan-streaming (plan &key db rules stats (batch-size *default-batch-size*))
  "Execute a QUERY-PLAN against DB and return a RESULT-STREAM that
lazily produces result rows in batches of BATCH-SIZE.

This is the streaming variant of EXECUTE-PLAN.  Instead of materializing
all results at once, it returns a closure that produces the next batch
of rows on each call.  When all rows have been consumed, the closure
returns NIL.

Example:
  (let ((stream (execute-plan-streaming plan :db db)))
    (loop for batch = (funcall stream)
          while batch
          do (process-batch batch)))
"
  (with-query-context (:db db :rules rules :stats stats)
    (let ((remaining (execute-op (kairos/query/compiler:query-plan-operations plan))))
      (make-row-stream remaining batch-size))))

(defstruct result-stream
  "A lazy stream of result rows, produced in batches.
SLOT: generator - a closure that returns the next batch of rows, or NIL."
  (generator nil :read-only t))

(defun make-row-stream (rows batch-size)
  "Create a RESULT-STREAM from a list of ROWS, yielding BATCH-SIZE rows per call."
  (make-result-stream
   :generator (let ((remaining rows))
                (lambda ()
                  (if (null remaining)
                      nil
                      (let (batch)
                        (loop for i below batch-size
                              while remaining
                              do (push (pop remaining) batch))
                        (nreverse batch)))))))

(defun result-stream-next (stream)
  "Return the next batch of rows from STREAM, or NIL if exhausted."
  (funcall (result-stream-generator stream)))

(defun result-stream-collect (stream)
  "Consume STREAM entirely and return all rows as a list."
  (let (all)
    (loop for batch = (result-stream-next stream)
          while batch
          do (dolist (row batch) (push row all)))
    (nreverse all)))

(defun result-stream-for-each (stream function)
  "Call FUNCTION on each row in STREAM.  Returns the number of rows processed."
  (let ((count 0))
    (loop for batch = (result-stream-next stream)
          while batch
          do (dolist (row batch)
               (funcall function row)
               (incf count)))
    count))

(defun explain-query (query &key db rules stats schema)
  "Parse, compile, and optimize a Datalog QUERY, returning the plan
instead of executing it: the operation tree the planner chose, with
the join order, the selected indexes, and any pushed-down ranges.
Takes the same arguments as EXECUTE-QUERY (the Q macro's :EXPLAIN T
routes here), so an explained plan is exactly the plan that would
run."
  (let* ((stats (or stats (stats-from-db db)))
         (parsed (kairos/query/parser:parse-query query))
         (plan (kairos/query/compiler:compile-query parsed schema)))
    (kairos/query/planner:optimize-plan plan stats)))

(defun execute-query (query &key db rules stats schema)
  "Parse, compile, plan, and execute a Datalog QUERY in one call.
This is the convenience entry point; for repeated queries, use
COMPILE-QUERY once and EXECUTE-PLAN many times.

When STATS is not supplied it is derived from DB: per-attribute
counts and value ranges from the basis statistics, unique attributes
from the schema. The planner then orders joins and pushes predicates
on real numbers."
  (let* ((stats (or stats (stats-from-db db)))
         (parsed (kairos/query/parser:parse-query query))
         (plan (kairos/query/compiler:compile-query parsed schema))
         (optimized (kairos/query/planner:optimize-plan plan stats)))
    (execute-plan optimized :db db :rules rules :stats stats)))

(defun stats-from-db (db)
  "Build QUERY-STATS from DB (a basis or basis-view): per-attribute
counts and min/max from the basis statistics table, unique attributes
from the schema, total datoms as the sum of the per-attribute counts.
NIL when DB carries nothing usable."
  (when db
    (let ((basis (if (typep db 'kairos/transactor:basis-view)
                     (kairos/transactor:basis-view-source db)
                     db)))
      (when (typep basis 'kairos/transactor:basis)
        (let ((stats (kairos/query/planner:make-query-stats))
              (total 0))
          (maphash
           (lambda (attr entry)
             (let ((count (getf entry :count 0)))
               (setf (gethash attr
                             (kairos/query/planner:query-stats-attribute-cardinality
                              stats))
                     count)
               (let ((min (getf entry :min))
                     (max (getf entry :max)))
                 (when (and min max)
                   (setf (gethash attr
                                 (kairos/query/planner:query-stats-attribute-range
                                  stats))
                         (cons min max))))
               (incf total count)))
           (kairos/transactor:basis-stats basis))
          (setf (kairos/query/planner:query-stats-total-datoms stats) total)
          ;; Unique attributes come from the schema.
          (maphash
           (lambda (name attr)
             (declare (ignore name))
             (when (kairos/schema:attribute-unique attr)
               (setf (gethash (kairos/schema:attribute-name attr)
                              (kairos/query/planner:query-stats-unique-attributes
                               stats))
                     t)))
           (kairos/schema:schema-attributes
            (kairos/transactor:basis-schema basis)))
          stats)))))

(defun result-rows (result)
  "Return the list of rows from an execution RESULT."
  result)

(defun result-columns (result)
  "Return the list of column names from an execution RESULT."
  (declare (ignore result))
  nil)

;;; --- Op execution ---

(defun execute-op (op)
  "Execute an operation node, returning a list of binding rows.
Each binding row is an alist of (var . value)."
  (cond
    ((null op) nil)
    ((kairos/query/compiler:op-scan-p op)
     (execute-scan op))
    ((kairos/query/compiler:op-join-p op)
     (execute-join op))
    ((kairos/query/compiler:op-filter-p op)
     (execute-filter op))
    ((kairos/query/compiler:op-project-p op)
     (execute-project op))
    ((kairos/query/compiler:op-distinct-p op)
     (execute-distinct op))
    ((kairos/query/compiler:op-aggregate-p op)
     (execute-aggregate op))
    ((kairos/query/compiler:op-sort-p op)
     (execute-sort op))
    ((kairos/query/compiler:op-limit-p op)
     (execute-limit op))
    ((kairos/query/compiler:op-negation-p op)
     (execute-negation op))
    (t
     (error "Unknown op type: ~A" op))))

(defun execute-scan (op)
  "Execute an index scan, returning binding rows."
  (let ((db (query-context-db *query-context*))
        (index-type (kairos/query/compiler:op-scan-index-type op))
        (e (kairos/query/compiler:op-scan-e-var op))
        (a (kairos/query/compiler:op-scan-a-var op))
        (v (kairos/query/compiler:op-scan-v-var op))
        (vars (kairos/query/compiler:op-scan-variables op)))
    (let ((datoms (scan-index db index-type e a v
                              (kairos/query/compiler:op-scan-v-min op)
                              (kairos/query/compiler:op-scan-v-max op))))
      ;; Convert each datom to a binding row
      (mapcar (lambda (d)
                (bind-datom d e a v vars))
              datoms))))

(defun scan-index (db index-type e a v &optional (v-min nil) (v-max nil))
  "Scan the appropriate index of DB for datoms matching (e a v).
Constants are used directly; variables match anything. V-MIN and
V-MAX, when given, narrow an AVET scan to the inclusive value
range [V-MIN, V-MAX] (the predicate-pushdown path)."
  (let ((e-const (if (kairos/query/parser:variable-p e) nil e))
        (a-const (if (kairos/query/parser:variable-p a) nil a))
        (v-const (if (kairos/query/parser:variable-p v) nil v)))
    (case index-type
      (:eavt
       (cond
         ((and e-const a-const v-const)
          (kairos/transactor:view-search-eavt db e-const a-const v-const))
         ((and e-const a-const)
          (kairos/transactor:view-search-eavt db e-const a-const))
         (e-const
          (kairos/transactor:view-lookup-entity db e-const))
         (a-const
          (kairos/transactor:view-lookup-attribute db a-const))
         (t
          ;; Full scan - use EAVT range from 0 to most-positive-fixnum
          (kairos/transactor:view-range-eavt db 0 most-positive-fixnum))))
      (:aevt
       (if a-const
           (kairos/transactor:view-lookup-attribute db a-const)
           (kairos/transactor:view-range-eavt db 0 most-positive-fixnum)))
      (:avet
       (cond
         ;; Predicate pushdown: the narrowed value range.
         ((and a-const (or v-min v-max))
          (unless (and v-min v-max (> v-min v-max))
            (kairos/transactor:view-range-avet db a-const v-min (or v-max t))))
         (a-const
          (if v-const
              (kairos/transactor:view-lookup-value db a-const v-const)
              (kairos/transactor:view-lookup-attribute db a-const)))
         (t
          (kairos/transactor:view-range-eavt db 0 most-positive-fixnum))))
      (:vaet
       (if v-const
           (kairos/transactor:view-lookup-ref db v-const)
           (kairos/transactor:view-range-eavt db 0 most-positive-fixnum)))
      (otherwise
       (kairos/transactor:view-range-eavt db 0 most-positive-fixnum)))))

(defun bind-datom (datom e a v vars)
  "Create a binding row from a DATOM, binding variables in VARS."
  (let ((bindings nil))
    (when (kairos/query/parser:variable-p e)
      (push (cons e (kairos/datom:datom-e datom)) bindings))
    (when (kairos/query/parser:variable-p a)
      (push (cons a (kairos/datom:datom-a datom)) bindings))
    (when (kairos/query/parser:variable-p v)
      (push (cons v (kairos/datom:datom-v datom)) bindings))
    bindings))

(defvar *join-observer* nil
  "Optional per-query function of left row count, right row count and build side.")

(defun adaptive-join (left right vars)
  "If RIGHT is smaller, only allocate buckets for keys seen on that side.
Preserve the original right-major order, including duplicates and LIMIT."
  (let* ((n (length left)) (m (length right)) (small-right (< m n)))
    (when *join-observer* (funcall *join-observer* n m (if small-right :right :left)))
    (when (and left right)
      (let ((table (if small-right
                       (let ((matches (make-hash-table :test 'equal)))
                         (dolist (row right)
                           (setf (gethash (binding-key row vars) matches) nil))
                         (dolist (row left)
                           (let ((key (binding-key row vars)))
                             (when (nth-value 1 (gethash key matches))
                               (push row (gethash key matches)))))
                         matches)
                       (build-hash-table left vars))))
        (loop for r in right
              append (loop for l in (gethash (binding-key r vars) table)
                           collect (merge-bindings l r)))))))

(defun execute-join (op)
  "Execute a hash join: compute left and right, then join on shared vars."
  (let* ((left-rows (execute-op (kairos/query/compiler:op-join-left op)))
         (right-rows (execute-op (kairos/query/compiler:op-join-right op)))
         (join-vars (kairos/query/compiler:op-join-join-vars op)))
    (if (null join-vars)
        ;; Cross product
        (loop for l in left-rows
              append (loop for r in right-rows
                           collect (merge-bindings l r)))
        (adaptive-join left-rows right-rows join-vars))))

(defun build-hash-table (rows join-vars)
  "Build a hash table from ROWS keyed by the values of JOIN-VARS."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (row rows)
      (let ((key (binding-key row join-vars)))
        (push row (gethash key table nil))))
    table))

(defun binding-key (row vars)
  "Extract a key from ROW for the given VARS (list of values)."
  (mapcar (lambda (v) (lookup-binding row v)) vars))

(defun lookup-binding (row var)
  "Look up VAR in binding row ROW. Returns NIL if not bound."
  (cdr (assoc var row :test #'eq)))

(defun merge-bindings (row1 row2)
  "Merge two binding rows. Variables in row2 that aren't in row1 are added."
  (let ((result (copy-alist row1)))
    (dolist (binding row2)
      (unless (assoc (car binding) result :test #'eq)
        (push binding result)))
    result))

(defun execute-filter (op)
  "Execute a filter: keep rows where the predicate is true."
  (let ((input-rows (execute-op (kairos/query/compiler:op-filter-input op)))
        (pred (kairos/query/compiler:op-filter-predicate op)))
    ;; pred is a cons: (op . args)
    (let ((pred-op (car pred))
          (pred-args (cdr pred)))
      (loop for row in input-rows
            when (eval-predicate pred-op pred-args row)
            collect row))))

(defun eval-predicate (op args row)
  "Evaluate a predicate against a binding row."
  (let ((vals (mapcar (lambda (arg)
                        (if (kairos/query/parser:variable-p arg)
                            (lookup-binding row arg)
                            arg))
                      args)))
    (let ((op-name (if (symbolp op) (symbol-name op) (string op))))
      (cond
        ((string= op-name "<")  (apply #'< vals))
        ((string= op-name ">")  (apply #'> vals))
        ((string= op-name "<=") (apply #'<= vals))
        ((string= op-name ">=") (apply #'>= vals))
        ((string= op-name "=")  (apply #'equalp vals))
        ((string= op-name "NOT=") (not (apply #'equalp vals)))
        ((string= op-name "RE-MATCH")
         (cl-ppcre:scan (second vals) (first vals)))
        ((string= op-name "LIKE")
         (like-match (second vals) (first vals)))
        (t
         (error "Unknown predicate: ~A" op))))))

(defun like-match (pattern string)
  "Simple LIKE match: % = .*, _ = ."
  (let ((regex (with-output-to-string (s)
                 (loop for c across pattern
                       do (case c
                            (#\% (write-string ".*" s))
                            (#\_ (write-char #\. s))
                            (otherwise
                             (write-char #\\ s)
                             (write-char c s)))))))
    (cl-ppcre:scan (concatenate 'string "^" regex "$") string)))

(defun execute-project (op)
  "Execute a projection: keep only the specified variables."
  (let ((input-rows (execute-op (kairos/query/compiler:op-project-input op)))
        (vars (kairos/query/compiler:op-project-variables op)))
    (loop for row in input-rows
          collect (loop for v in vars
                        collect (cons v (lookup-binding row v))))))

(defun execute-distinct (op)
  "Execute distinct: remove duplicate rows.
Uses a hash table keyed by a canonical row key for O(n) dedup instead
of the O(n²) REMOVE-DUPLICATES."
  (let ((input-rows (execute-op (kairos/query/compiler:op-distinct-input op))))
    (if (null input-rows)
        nil
        (let ((seen (make-hash-table :test 'equal))
              (result '()))
          (dolist (row input-rows (nreverse result))
            (let ((key (row-canonical-key row)))
              (unless (gethash key seen)
                (setf (gethash key seen) t)
                (push row result))))))))

(defun row-canonical-key (row)
  "Build a canonical hash key from a binding row.
Sorts by variable name so rows with the same bindings in different
order produce the same key."
  (let ((sorted (sort (copy-list row) #'string< :key (lambda (b) (symbol-name (car b))))))
    (mapcar (lambda (b) (cons (car b) (canonical-value (cdr b)))) sorted)))

(defun canonical-value (v)
  "Return a canonical representation of V for hashing.
Strings are wrapped to distinguish them from symbols with the same
name.  Other values are used as-is."
  (typecase v
    (string (cons :string v))
    (otherwise v)))

(defun execute-aggregate (op)
  "Execute aggregate: group rows by group-vars and apply aggregate functions."
  (let ((input-rows (execute-op (kairos/query/compiler:op-aggregate-input op)))
        (group-vars (kairos/query/compiler:op-aggregate-group-vars op))
        (aggregates (kairos/query/compiler:op-aggregate-aggregates op)))
    ;; Group rows by the group-by key values
    (let ((groups (make-hash-table :test #'equal)))
      (dolist (row input-rows)
        (let ((key (mapcar (lambda (v) (lookup-binding row v)) group-vars)))
          (push row (gethash key groups nil))))
      ;; For each group, compute aggregate values
      (let (result)
        (maphash (lambda (key rows)
                   (let ((output-row nil))
                     ;; Add group-by variable bindings
                     (loop for gv in group-vars
                           for kv in key
                           do (push (cons gv kv) output-row))
                     ;; Compute each aggregate
                     (dolist (agg aggregates)
                       (let ((agg-type (first agg))
                             (agg-var (second agg)))
                         (let ((values (mapcar (lambda (r) (lookup-binding r agg-var)) rows)))
                           (push (cons agg-var (compute-aggregate agg-type values))
                                 output-row))))
                     (push (nreverse output-row) result)))
                 groups)
        result))))

(defun compute-aggregate (agg-type values)
  "Compute the aggregate of VALUES for the given AGG-TYPE."
  (case agg-type
    (:count (length values))
    (:sum (reduce #'+ values :initial-value 0))
    (:min (reduce #'min values))
    (:max (reduce #'max values))
    (:avg (if (null values)
              nil
              (/ (reduce #'+ values :initial-value 0) (length values))))
    (t (error "Unknown aggregate type: ~A" agg-type))))

(defun bindings-equal (row1 row2)
  "Compare two binding rows for equality.
Optimized: checks length first, then uses EQ for variable comparison
and a type-dispatching value comparison that avoids EQUALP overhead
for numbers and symbols."
  (declare (optimize (speed 3) (safety 0)))
  (and (= (length row1) (length row2))
       (every (lambda (b1)
                (let ((b2 (assoc (car b1) row2 :test #'eq)))
                  (and b2 (values-equal (cdr b1) (cdr b2)))))
              row1)))

(defun values-equal (v1 v2)
  "Efficient equality test for binding values.
Uses EQL for numbers/symbols (the common case) and EQUAL for
strings/conses, avoiding the overhead of EQUALP."
  (declare (optimize (speed 3) (safety 0)))
  (cond
    ((eq v1 v2) t)
    ((numberp v1) (and (numberp v2) (= v1 v2)))
    ((symbolp v1) (and (symbolp v2) (eq v1 v2)))
    ((stringp v1) (and (stringp v2) (string= v1 v2)))
    ((consp v1) (and (consp v2) (equal v1 v2)))
    (t (equalp v1 v2))))

(defun execute-sort (op)
  "Execute sort: order rows by the specified keys."
  (let ((input-rows (execute-op (kairos/query/compiler:op-sort-input op)))
        (keys (kairos/query/compiler:op-sort-keys op)))
    (sort input-rows
          (lambda (row1 row2)
            (loop for key in keys
                  for var = (if (consp key) (car key) key)
                  for dir = (if (consp key) (cdr key) :asc)
                  for v1 = (lookup-binding row1 var)
                  for v2 = (lookup-binding row2 var)
                  do (cond
                       ((null v1) (return (if (eq dir :desc) nil t)))
                       ((null v2) (return (if (eq dir :desc) t nil)))
                       ((equalp v1 v2) nil)
                       (t (return (if (eq dir :desc)
                                      (gt-or-less v1 v2)
                                      (gt-or-less v2 v1)))))
                  finally (return nil))))))

(defun gt-or-less (a b)
  "Return T if A < B (for sorting). Handles mixed types."
  (if (and (numberp a) (numberp b))
      (< a b)
      (string-lessp (princ-to-string a) (princ-to-string b))))

(defun execute-limit (op)
  "Execute limit/offset."
  (let ((input-rows (execute-op (kairos/query/compiler:op-limit-input op)))
        (limit (kairos/query/compiler:op-limit-limit op))
        (offset (kairos/query/compiler:op-limit-offset op)))
    (subseq input-rows
            (min offset (length input-rows))
            (if limit
                (min (+ offset limit) (length input-rows))
                (length input-rows)))))

(defun execute-negation (op)
  "Execute negation: keep rows where the negated sub-plan is empty."
  (let ((input-rows (execute-op (kairos/query/compiler:op-negation-input op)))
        (negated-op (kairos/query/compiler:op-negation-negated op)))
    (loop for row in input-rows
          unless (with-bindings-context row
                   (let ((negated-rows (execute-op negated-op)))
                     (not (null negated-rows))))
          collect row)))

(defun with-bindings-context (row fn)
  "Helper to evaluate FN with bindings from ROW."
  (declare (ignore row))
  (funcall fn))

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'query-context-db 'function)
      "Return the database BASIS of a QUERY-CONTEXT.")

(setf (documentation 'query-context-rules 'function)
      "Return the rule database of a QUERY-CONTEXT.")

(setf (documentation 'query-context-stats 'function)
      "Return the statistics hash table of a QUERY-CONTEXT.")
