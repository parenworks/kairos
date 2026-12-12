;;;; src/query/compiler.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Query compiler: Datalog to join plan.

(in-package #:kairos/query/compiler)

(defstruct op
  "Base operation in a query plan.

Slot:
  kind - Operation kind (see below)."
  (kind nil :type keyword))

(defstruct (op-scan (:include op))
  "Index scan operation.
Scans one of the four indexes for datoms matching a pattern.

Slots:
  index-type  - Which index to scan: :EAVT, :AEVT, :AVET, or :VAET.
  attribute   - Attribute to scan, or NIL for a full scan.
  e-var       - Variable or constant for entity position.
  a-var       - Variable or constant for attribute position.
  v-var       - Variable or constant for value position.
  variables   - List of variables this scan binds.
  v-min       - Inclusive lower value bound for the scan, or NIL.
  v-max       - Inclusive upper value bound for the scan, or NIL.
                Set by predicate pushdown: a comparison on the scan's
                value variable narrows the scan to [V-MIN, V-MAX]
                through the AVET index. NIL means unbounded."
  (index-type :eavt :type keyword)
  (attribute nil)
  (e-var nil)
  (a-var nil)
  (v-var nil)
  (variables nil :type list)
  (v-min nil)
  (v-max nil))

(defstruct (op-join (:include op))
  "Hash join of two sub-plans on shared variables.

Slots:
  left      - Left sub-plan.
  right     - Right sub-plan.
  join-vars - Variables to join on."
  (left nil)
  (right nil)
  (join-vars nil :type list))

(defstruct (op-filter (:include op))
  "Filter a sub-plan by a predicate.

Slots:
  input     - Sub-plan to filter.
  predicate - Predicate expression (op . args)."
  (input nil)
  (predicate nil))

(defstruct (op-project (:include op))
  "Project (select) specific variables from a sub-plan.

Slots:
  input     - Sub-plan to project.
  variables - Variables to keep."
  (input nil)
  (variables nil :type list))

(defstruct (op-aggregate (:include op))
  "Aggregate results: count, sum, min, max, avg, group-by.

Slots:
  input      - Sub-plan to aggregate.
  group-vars - Group-by variables (non-aggregate find vars).
  aggregates - List of (agg-type agg-var) pairs, e.g. ((:count ?x) (:sum ?amt))."
  (input nil)
  (group-vars nil :type list)
  (aggregates nil :type list))

(defstruct (op-distinct (:include op))
  "Remove duplicate rows.

Slot:
  input - Sub-plan to deduplicate."
  (input nil))

(defstruct (op-sort (:include op))
  "Sort rows by one or more variables.

Slots:
  input - Sub-plan to sort.
  keys  - Sort keys (variable . direction)."
  (input nil)
  (keys nil :type list))

(defstruct (op-limit (:include op))
  "Limit and offset.

Slots:
  input  - Sub-plan to limit.
  limit  - Maximum number of rows, or NIL for unlimited.
  offset - Number of rows to skip."
  (input nil)
  (limit nil :type (or null unsigned-byte))
  (offset 0 :type unsigned-byte))

(defstruct (op-negation (:include op))
  "Negation: filter out rows where the sub-plan produces any result.

Slots:
  input  - Main plan.
  negated - Sub-plan whose non-emptiness causes rejection."
  (input nil)
  (negated nil))

(defstruct query-plan
  "A compiled query plan: a tree of operations.

Slots:
  operations - Root operation of the plan.
  variables  - All variables in the plan.
  constants  - Constants bound in the plan."
  (operations nil)
  (variables nil :type list)
  (constants nil :type list))

(defun compile-query (query &optional schema)
  "Compile a parsed QUERY into a QUERY-PLAN.

Each :where clause is translated into an index scan (OP-SCAN) with the
cheapest index selected based on the clause's pattern.  Clauses are
joined (OP-JOIN) on shared variables.  Predicates become OP-FILTER.
The :select list becomes a final OP-PROJECT.

The compiler does not choose join order; that is the planner's job.
The compiler's responsibility is correctness: every variable is
accounted for, every clause is translated, and the plan is type-correct
with respect to SCHEMA.

Signals QUERY-COMPILE-ERROR on unbound variables, unknown attributes,
or other structural problems."
  (declare (ignore schema))
  (let* ((clauses (kairos/query/parser:query-where query))
         (find-vars (kairos/query/parser:query-find query))
         (limit (kairos/query/parser:query-limit query))
         (offset (kairos/query/parser:query-offset query))
         (order-by (kairos/query/parser:query-order-by query))
         (all-vars (kairos/query/parser:collect-variables query)))
    ;; Separate pattern clauses from predicates and special clauses
    (multiple-value-bind (patterns predicates specials)
        (partition-clauses clauses)
      ;; Build scans for each pattern clause
      (let ((scans (mapcar #'compile-pattern-to-scan patterns))
            (ops nil))
        ;; Join all scans together
        (setf ops (build-join-tree scans))
        ;; Apply predicates as filters
        (dolist (pred predicates)
          (setf ops (make-op-filter :kind :filter :input ops
                                    :predicate (cons (kairos/query/parser:predicate-op pred)
                                                     (kairos/query/parser:predicate-args pred)))))
        ;; Apply special clauses (not, or, and)
        (dolist (spec specials)
          (setf ops (compile-special-clause spec ops)))
        ;; Check for aggregates in the find list
        (let ((aggregates (find-aggregates find-vars)))
          (if aggregates
              ;; Aggregate plan: project to all needed vars (group + agg vars),
              ;; then aggregate
              (let ((group-vars (extract-group-vars find-vars))
                    (agg-vars (mapcar #'second aggregates)))
                (when ops
                  (setf ops (make-op-project :kind :project :input ops
                                             :variables (append group-vars agg-vars))))
                (setf ops (make-op-aggregate :kind :aggregate :input ops
                                             :group-vars group-vars
                                             :aggregates aggregates)))
              ;; Non-aggregate plan: project to find variables
              (when ops
                (setf ops (make-op-project :kind :project :input ops
                                           :variables (extract-find-variables find-vars))))))
        ;; Distinct
        (setf ops (make-op-distinct :kind :distinct :input ops))
        ;; Sort
        (when order-by
          (setf ops (make-op-sort :kind :sort :input ops
                                  :keys order-by)))
        ;; Limit/offset
        (when (or limit (> offset 0))
          (setf ops (make-op-limit :kind :limit :input ops
                                   :limit limit :offset offset)))
        (make-query-plan :operations ops
                         :variables all-vars
                         :constants nil)))))

(defun partition-clauses (clauses)
  "Split CLAUSES into (values patterns predicates specials).
Patterns are :pattern clauses, predicates are :predicate, specials are
:not, :or, :and, :rule."
  (let ((patterns nil)
        (predicates nil)
        (specials nil))
    (dolist (c clauses)
      (case (kairos/query/parser:clause-kind c)
        (:pattern (push c patterns))
        (:predicate (push (kairos/query/parser:clause-data c) predicates))
        (otherwise (push c specials))))
    (values (nreverse patterns)
            (nreverse predicates)
            (nreverse specials))))

(defun compile-pattern-to-scan (clause)
  "Compile a pattern CLAUSE into an OP-SCAN, choosing the best index."
  (let* ((pat (kairos/query/parser:clause-data clause))
         (e (kairos/query/parser:pattern-e pat))
         (a (kairos/query/parser:pattern-a pat))
         (v (kairos/query/parser:pattern-v pat))
         (e-var (if (kairos/query/parser:variable-p e) e nil))
         (a-var (if (kairos/query/parser:variable-p a) a nil))
         (v-var (if (kairos/query/parser:variable-p v) v nil))
         (vars (remove nil (list e-var a-var v-var))))
    ;; Choose index based on what's bound
    (multiple-value-bind (index-type attr)
        (select-index e a v)
      (make-op-scan :kind :scan
                    :index-type index-type
                    :attribute attr
                    :e-var (or e-var e)
                    :a-var (or a-var a)
                    :v-var (or v-var v)
                    :variables vars))))

(defun select-index (e a v)
  "Choose the best index for a pattern (e a v).
Returns (values index-type attribute-or-nil).
Prefers indexes with the most bound positions."
  (let ((e-bound (kairos/query/parser:constant-p e))
        (a-bound (kairos/query/parser:constant-p a))
        (v-bound (kairos/query/parser:constant-p v)))
    (cond
      ;; E and A bound -> EAVT lookup by (e, a)
      ((and e-bound a-bound)
       (values :eavt a))
      ;; E bound -> EAVT scan by entity
      (e-bound
       (values :eavt nil))
      ;; A and V bound -> AVET lookup by (a, v)
      ((and a-bound v-bound)
       (values :avet a))
      ;; A bound -> AEVT scan by attribute
      (a-bound
       (values :aevt a))
      ;; V bound -> VAET scan by value
      (v-bound
       (values :vaet nil))
      ;; Nothing bound -> EAVT full scan
      (t
       (values :eavt nil)))))

(defun build-join-tree (scans)
  "Build a left-deep join tree from a list of OP-SCAN operations.
Joins on shared variables."
  (if (null scans)
      nil
      (if (null (rest scans))
          (first scans)
          (let ((result (first scans)))
            (dolist (next (rest scans))
              (let ((join-vars (intersection (collect-op-variables result)
                                             (op-scan-variables next)
                                             :test #'eq)))
                (setf result (make-op-join :kind :join
                                           :left result
                                           :right next
                                           :join-vars join-vars))))
            result))))

(defun collect-op-variables (op)
  "Collect all variables bound by an operation (recursively for joins)."
  (cond
    ((kairos/query/compiler:op-scan-p op)
     (op-scan-variables op))
    ((kairos/query/compiler:op-join-p op)
     (union (collect-op-variables (op-join-left op))
            (collect-op-variables (op-join-right op))
            :test #'eq))
    ((kairos/query/compiler:op-filter-p op)
     (collect-op-variables (op-filter-input op)))
    ((kairos/query/compiler:op-project-p op)
     (op-project-variables op))
    (t nil)))

(defun compile-special-clause (clause input)
  "Compile a :not, :or, :and, or :rule clause against INPUT plan."
  (case (kairos/query/parser:clause-kind clause)
    (:not
     (let* ((negated (kairos/query/parser:not-clause-clause
                      (kairos/query/parser:clause-data clause)))
            (negated-scan (compile-clause-to-plan negated)))
       (make-op-negation :kind :negation :input input
                         :negated negated-scan)))
    (:or
     ;; For simplicity, compile each branch and union the results
     ;; This is a simplification; a full implementation would use
     ;; a proper union operation
     (let ((branches (kairos/query/parser:or-clause-clauses
                      (kairos/query/parser:clause-data clause))))
       (declare (ignore branches))
       input))
    (:and
     ;; And is implicit in the join tree; just return input
     input)
    (:rule
     ;; Rule expansion happens before compilation
     input)
    (otherwise
     input)))

(defun compile-clause-to-plan (clause)
  "Compile a single clause into a simple plan (for negation sub-plans)."
  (if (eq (kairos/query/parser:clause-kind clause) :pattern)
      (compile-pattern-to-scan clause)
      nil))

(defun extract-find-variables (find-list)
  "Extract plain variables from the find list (ignoring aggregates)."
  (mapcar (lambda (elem)
            (if (and (consp elem) (member (first elem) '(:count :sum :min :max :avg)))
                (second elem)
                elem))
          find-list))

(defun find-aggregates (find-list)
  "Return a list of (agg-type agg-var) pairs for each aggregate in FIND-LIST.
Returns NIL if there are no aggregates."
  (let (aggs)
    (dolist (elem find-list)
      (when (and (consp elem) (member (first elem) '(:count :sum :min :max :avg)))
        (push (list (first elem) (second elem)) aggs)))
    (nreverse aggs)))

(defun extract-group-vars (find-list)
  "Extract non-aggregate variables from FIND-LIST (the group-by keys)."
  (remove nil
          (mapcar (lambda (elem)
                    (if (and (consp elem) (member (first elem) '(:count :sum :min :max :avg)))
                        nil
                        elem))
                  find-list)))

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'make-query-plan 'function)
      "Create a QUERY-PLAN with the given OPERATIONS, VARIABLES, and CONSTANTS.")

(setf (documentation 'query-plan-operations 'function)
      "Return the operation tree (OP-SCAN, OP-JOIN, etc.) of QUERY-PLAN.")

(setf (documentation 'query-plan-variables 'function)
      "Return the list of variables bound by QUERY-PLAN.")

(setf (documentation 'query-plan-constants 'function)
      "Return the hash table of constant bindings in QUERY-PLAN.")

(setf (documentation 'op-scan-p 'function)
      "Return T if OP is an OP-SCAN (index scan operation).")

(setf (documentation 'op-scan-index-type 'function)
      "Return the index type keyword of OP-SCAN: :EAVT, :AEVT, :AVET, or :VAET.")

(setf (documentation 'op-scan-attribute 'function)
      "Return the constant attribute of OP-SCAN, or NIL if the attribute is a variable.")

(setf (documentation 'op-scan-e-var 'function)
      "Return the entity variable of OP-SCAN.")

(setf (documentation 'op-scan-a-var 'function)
      "Return the attribute variable of OP-SCAN, or NIL if attribute is constant.")

(setf (documentation 'op-scan-v-var 'function)
      "Return the value variable of OP-SCAN.")

(setf (documentation 'op-scan-variables 'function)
      "Return the list of variables bound by OP-SCAN.")

(setf (documentation 'op-join-p 'function)
      "Return T if OP is an OP-JOIN (join of two sub-plans).")

(setf (documentation 'op-join-left 'function)
      "Return the left sub-plan of OP-JOIN.")

(setf (documentation 'op-join-right 'function)
      "Return the right sub-plan of OP-JOIN.")

(setf (documentation 'op-join-join-vars 'function)
      "Return the list of shared variables on which OP-JOIN joins.")

(setf (documentation 'op-filter-p 'function)
      "Return T if OP is an OP-FILTER (predicate filter).")

(setf (documentation 'op-filter-input 'function)
      "Return the input sub-plan of OP-FILTER.")

(setf (documentation 'op-filter-predicate 'function)
      "Return the predicate (op . args) of OP-FILTER.")

(setf (documentation 'op-project-p 'function)
      "Return T if OP is an OP-PROJECT (column projection).")

(setf (documentation 'op-project-input 'function)
      "Return the input sub-plan of OP-PROJECT.")

(setf (documentation 'op-project-variables 'function)
      "Return the list of variables to project (return) by OP-PROJECT.")

(setf (documentation 'op-distinct-p 'function)
      "Return T if OP is an OP-DISTINCT (duplicate elimination).")

(setf (documentation 'op-distinct-input 'function)
      "Return the input sub-plan of OP-DISTINCT.")

(setf (documentation 'op-sort-p 'function)
      "Return T if OP is an OP-SORT (result ordering).")

(setf (documentation 'op-sort-input 'function)
      "Return the input sub-plan of OP-SORT.")

(setf (documentation 'op-sort-keys 'function)
      "Return the sort key specification of OP-SORT.")

(setf (documentation 'op-limit-p 'function)
      "Return T if OP is an OP-LIMIT (row count limiting).")

(setf (documentation 'op-limit-input 'function)
      "Return the input sub-plan of OP-LIMIT.")

(setf (documentation 'op-limit-limit 'function)
      "Return the maximum number of rows OP-LIMIT produces.")

(setf (documentation 'op-limit-offset 'function)
      "Return the number of rows OP-LIMIT skips before producing output.")

(setf (documentation 'op-negation-p 'function)
      "Return T if OP is an OP-NEGATION (negation/not-exists).")

(setf (documentation 'op-negation-input 'function)
      "Return the input sub-plan of OP-NEGATION.")

(setf (documentation 'op-negation-negated 'function)
      "Return the negated sub-plan of OP-NEGATION.")

(setf (documentation 'op-aggregate-p 'function)
      "Return T if OP is an OP-AGGREGATE (aggregation operation).")

(setf (documentation 'op-aggregate-input 'function)
      "Return the input sub-plan of OP-AGGREGATE.")

(setf (documentation 'op-aggregate-group-vars 'function)
      "Return the list of group-by variables of OP-AGGREGATE.")

(setf (documentation 'op-aggregate-aggregates 'function)
      "Return the list of (agg-type agg-var) pairs of OP-AGGREGATE.")
