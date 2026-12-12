;;;; src/query/planner.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Query planner: join ordering, cost estimation, predicate pushdown.

(in-package #:kairos/query/planner)

(defstruct query-stats
  "Statistics about indexed attributes, used for cost estimation.

Slots:
  attribute-cardinality - Number of active datoms per attribute.
  attribute-range       - Attr to (MIN . MAX) of its values, for the
                         value types that compare (numbers, strings).
  unique-attributes     - Set of attributes known to be unique.
  total-datoms          - Total datom count in the database."
  (attribute-cardinality (make-hash-table :test 'eq))
  (attribute-range (make-hash-table :test 'eq))
  (unique-attributes (make-hash-table :test 'eq))
  (total-datoms 0 :type (unsigned-byte 64)))

(defparameter *stats* nil
  "Current query statistics, bound dynamically during planning.
When NIL, the planner uses default heuristics (all attributes equally
selective).")

(defun attribute-cardinality (stats attribute)
  "The active datom count for ATTRIBUTE in STATS, or a default."
  (or (and stats (gethash attribute (query-stats-attribute-cardinality stats)))
      100))

(defun attribute-range (stats attribute)
  "The (MIN . MAX) value range for ATTRIBUTE in STATS, or NIL."
  (and stats (gethash attribute (query-stats-attribute-range stats))))

(defun unique-attribute-p (stats attribute)
  "Whether ATTRIBUTE is known unique in STATS."
  (and stats (gethash attribute (query-stats-unique-attributes stats))))

(defun clamp-selectivity (x)
  "Clamp a selectivity estimate into [1/100000, 1]."
  (min 1.0 (max 0.00001 x)))

(defun optimize-plan (plan &optional stats)
  "Optimize a QUERY-PLAN by pushing predicates into scans, reordering
joins, and estimating costs from real statistics when available.

Returns a new plan with the same semantics but (hopefully) lower
execution cost.  The optimization strategy is:
  1. Push comparison predicates on a scan's value variable into the
     scan itself as an AVET range (predicate pushdown).
  2. Reorder joins to be most-selective-first (greedy heuristic).
  3. Merge adjacent projections and distinct operations."
  (let ((*stats* stats)
        (ops (kairos/query/compiler:query-plan-operations plan)))
    (setf ops (push-down-filters ops))
    (setf ops (reorder-joins ops stats))
    (kairos/query/compiler:make-query-plan
     :operations ops
     :variables (kairos/query/compiler:query-plan-variables plan)
     :constants (kairos/query/compiler:query-plan-constants plan))))

(defun estimate-selectivity (op stats)
  "Estimate the selectivity of an OP-SCAN: the fraction of total datoms
it will return.  A selectivity of 0.01 means the scan returns ~1% of
all datoms.  Lower is better (more selective).

With real statistics the estimate distinguishes: full scans (1.0),
attribute-bound scans (cardinality / total), constant-value scans
(1 / cardinality, or 1 / total for unique attributes), and range
scans (the fraction of the attribute's value range the pushed
predicate covers)."
  (if (kairos/query/compiler:op-scan-p op)
      (let ((total (max 1 (if stats (query-stats-total-datoms stats) 1000)))
            (attr (kairos/query/compiler:op-scan-attribute op))
            (v (kairos/query/compiler:op-scan-v-var op)))
        (cond
          ((null attr) 1.0)  ; full scan
          ;; A constant value: a point lookup.
          ((and v (not (kairos/query/parser:variable-p v)))
           (if (unique-attribute-p stats attr)
               (clamp-selectivity (/ 1 total))
               (clamp-selectivity (/ 1 (max 1 (attribute-cardinality stats attr))))))
          ;; A pushed range: the fraction of the value range covered.
          ((and (or (kairos/query/compiler:op-scan-v-min op)
                    (kairos/query/compiler:op-scan-v-max op))
                (range-fraction op attr)))
          (t
           (clamp-selectivity (/ (attribute-cardinality stats attr) total)))))
      1.0))

(defun range-fraction (op attr)
  "The fraction of ATTR's [min, max] value range that OP's scan bounds
cover, or NIL when it cannot be computed (no stats, or a string
range). Numeric only: string ranges have no meaningful width."
  (let* ((range (attribute-range *stats* attr))
         (min (and range (car range)))
         (max (and range (cdr range))))
    (when (and (numberp min) (numberp max)
               (kairos/query/compiler:op-scan-v-min op)
               (kairos/query/compiler:op-scan-v-max op)
               (> max min))
      (let ((lo (kairos/query/compiler:op-scan-v-min op))
            (hi (kairos/query/compiler:op-scan-v-max op)))
        (when (and (numberp lo) (numberp hi))
          (clamp-selectivity (/ (- hi lo) (- max min))))))))

(defun estimate-filter-selectivity (predicate input stats)
  "Estimate the fraction of rows a comparison PREDICATE keeps, given
the INPUT plan it filters. With attribute range statistics the
estimate is the fraction of the value range the comparison covers;
without them, 0.5 (the classic default).

PREDICATE is (op var constant) or (op constant var); the variable
must be bound as the value of some scan with a constant attribute
for the statistics to apply."
  (flet ((var-and-const (args)
           (let ((a (first args)) (b (second args)))
             (cond ((and (kairos/query/parser:variable-p a)
                         (not (kairos/query/parser:variable-p b)))
                    (values a b))
                   ((and (kairos/query/parser:variable-p b)
                         (not (kairos/query/parser:variable-p a)))
                    (values b a))
                   (t (values nil nil))))))
    (multiple-value-bind (var const)
        (var-and-const (rest predicate))
      (let ((attr (and var (find-value-attribute input var))))
        (if (and var attr (numberp const))
            (let* ((range (attribute-range stats attr))
                   (min (and range (car range)))
                   (max (and range (cdr range))))
              (if (and (numberp min) (numberp max) (> max min))
                  (case (first predicate)
                    ((> >=) (clamp-selectivity (/ (- max const) (- max min))))
                    ((< <=) (clamp-selectivity (/ (- const min) (- max min))))
                    ((=)    (clamp-selectivity
                             (/ 1 (max 1 (attribute-cardinality stats attr)))))
                    (otherwise 0.5))
                  0.5))
            0.5)))))

(defun find-value-attribute (op var)
  "The constant attribute of the scan in OP's tree that binds VAR as
its value, or NIL. Used to correlate a filter's variable with the
attribute whose statistics apply."
  (cond ((null op) nil)
        ((kairos/query/compiler:op-scan-p op)
         (and (eq (kairos/query/compiler:op-scan-v-var op) var)
              (kairos/query/compiler:op-scan-attribute op)))
        ((kairos/query/compiler:op-join-p op)
         (or (find-value-attribute
              (kairos/query/compiler:op-join-left op) var)
             (find-value-attribute
              (kairos/query/compiler:op-join-right op) var)))
        (t (let ((input (wrapper-input op)))
             (and input (find-value-attribute input var))))))

(defun estimate-cardinality (op stats)
  "Estimate the number of rows an operation will produce.
Used by REORDER-JOINS to choose the smallest intermediate results."
  (cond
    ((kairos/query/compiler:op-scan-p op)
     (let ((total (if stats (query-stats-total-datoms stats) 1000)))
       (max 1 (floor (* total (estimate-selectivity op stats))))))
    ((kairos/query/compiler:op-join-p op)
     (* (estimate-cardinality (kairos/query/compiler:op-join-left op) stats)
        (estimate-cardinality (kairos/query/compiler:op-join-right op) stats)
        0.1))  ; join selectivity factor
    ((kairos/query/compiler:op-filter-p op)
     (floor (* (estimate-cardinality (kairos/query/compiler:op-filter-input op) stats)
               (estimate-filter-selectivity
                (kairos/query/compiler:op-filter-predicate op)
                (kairos/query/compiler:op-filter-input op)
                stats))))
    ((kairos/query/compiler:op-project-p op)
     (estimate-cardinality (kairos/query/compiler:op-project-input op) stats))
    ((kairos/query/compiler:op-distinct-p op)
     (estimate-cardinality (kairos/query/compiler:op-distinct-input op) stats))
    (t 100)))

(defun wrapper-input (op)
  "The single input sub-op of a wrapper operation, or NIL for scans
and joins."
  (cond ((kairos/query/compiler:op-filter-p op)
         (kairos/query/compiler:op-filter-input op))
        ((kairos/query/compiler:op-project-p op)
         (kairos/query/compiler:op-project-input op))
        ((kairos/query/compiler:op-distinct-p op)
         (kairos/query/compiler:op-distinct-input op))
        ((kairos/query/compiler:op-sort-p op)
         (kairos/query/compiler:op-sort-input op))
        ((kairos/query/compiler:op-limit-p op)
         (kairos/query/compiler:op-limit-input op))
        ((kairos/query/compiler:op-aggregate-p op)
         (kairos/query/compiler:op-aggregate-input op))
        ((kairos/query/compiler:op-negation-p op)
         (kairos/query/compiler:op-negation-input op))
        (t nil)))

(defun (setf wrapper-input) (new op)
  (cond ((kairos/query/compiler:op-filter-p op)
         (setf (kairos/query/compiler:op-filter-input op) new))
        ((kairos/query/compiler:op-project-p op)
         (setf (kairos/query/compiler:op-project-input op) new))
        ((kairos/query/compiler:op-distinct-p op)
         (setf (kairos/query/compiler:op-distinct-input op) new))
        ((kairos/query/compiler:op-sort-p op)
         (setf (kairos/query/compiler:op-sort-input op) new))
        ((kairos/query/compiler:op-limit-p op)
         (setf (kairos/query/compiler:op-limit-input op) new))
        ((kairos/query/compiler:op-aggregate-p op)
         (setf (kairos/query/compiler:op-aggregate-input op) new))
        ((kairos/query/compiler:op-negation-p op)
         (setf (kairos/query/compiler:op-negation-input op) new))
        (t new)))

;;; ---------------------------------------------------------------------------
;;; Join reordering: greedy most-selective-first
;;; ---------------------------------------------------------------------------

(defun reorder-joins (ops stats)
  "Reorder every join tree in OPS so its scans execute
most-selective-first.

The greedy heuristic: start with the scan of smallest estimated
cardinality, then repeatedly join with the scan sharing the most
already-bound variables (ties broken by smallest cardinality), so each
hash join builds on the smallest intermediate result. Inner hash
joins over conjunctive patterns commute, so any order is semantically
equivalent; only the cost changes."
  (labels ((reorder (op)
             (cond ((null op) nil)
                   ((kairos/query/compiler:op-join-p op)
                    (let ((scans (collect-scans op)))
                      (if (and scans (rest scans))
                          (rebuild-join-tree scans stats)
                          op)))
                   (t
                    (let ((input (wrapper-input op)))
                      (if input
                          (let ((reordered (reorder input)))
                            (setf (wrapper-input op) reordered)
                            op)
                          op))))))
    (reorder ops)))

(defun collect-scans (op)
  "All OP-SCAN leaves of a join tree, in tree order."
  (cond ((null op) nil)
        ((kairos/query/compiler:op-scan-p op) (list op))
        ((kairos/query/compiler:op-join-p op)
         (append (collect-scans (kairos/query/compiler:op-join-left op))
                 (collect-scans (kairos/query/compiler:op-join-right op))))
        (t (let ((input (wrapper-input op)))
             (if input (collect-scans input) nil)))))

(defun rebuild-join-tree (scans stats)
  "Greedily rebuild a left-deep join tree from SCANS: smallest first,
then most shared variables, then smallest cardinality."
  (let ((remaining (sort (copy-list scans) #'<
                         :key (lambda (s) (estimate-cardinality s stats))))
        (tree nil)
        (bound-vars nil))
    ;; The first scan: the most selective one.
    (setf tree (pop remaining)
          bound-vars (kairos/query/compiler:op-scan-variables tree))
    (loop while remaining
          do (let ((best nil) (best-shared -1))
               (dolist (scan remaining)
                 (let* ((vars (kairos/query/compiler:op-scan-variables scan))
                        (shared (length (intersection bound-vars vars :test #'eq))))
                   (when (> shared best-shared)
                     (setf best scan best-shared shared))))
               (let* ((vars (kairos/query/compiler:op-scan-variables best))
                      (join-vars (intersection bound-vars vars :test #'eq)))
                 (setf tree (kairos/query/compiler:make-op-join
                             :kind :join
                             :left tree
                             :right best
                             :join-vars join-vars)
                       bound-vars (union bound-vars vars))
                 (setf remaining (remove best remaining :count 1 :test #'eq)))))
    tree))

;;; ---------------------------------------------------------------------------
;;; Predicate pushdown: comparisons become AVET range scans
;;; ---------------------------------------------------------------------------

(defun push-down-filters (ops)
  "Push comparison predicates on a scan's value variable into the scan
itself as an AVET range scan.

A filter like (> ?age 30) over a plan containing the scan for
(?p :person/age ?age) rewrites that scan to range bounds and (when
the comparison is non-strict) disappears. Strict comparisons (< >)
narrow the scan but keep the filter: the scan bounds are inclusive,
so the boundary value needs the exact test. A scan is only rewritten
when its entity is a variable and its attribute is constant: an
AVET range constrains attribute and value, not entity."
  (labels ((pushdown (op)
             (cond ((null op) nil)
                   ((kairos/query/compiler:op-filter-p op)
                    (let ((input (pushdown (kairos/query/compiler:op-filter-input op))))
                      (case (push-predicate (kairos/query/compiler:op-filter-predicate op)
                                            input)
                        (:pushed input)  ; fully subsumed by the scan
                        (otherwise
                         (setf (kairos/query/compiler:op-filter-input op) input)
                         op))))
                   ((kairos/query/compiler:op-join-p op)
                    (setf (kairos/query/compiler:op-join-left op)
                          (pushdown (kairos/query/compiler:op-join-left op))
                          (kairos/query/compiler:op-join-right op)
                          (pushdown (kairos/query/compiler:op-join-right op)))
                    op)
                   (t
                    (let ((input (wrapper-input op)))
                      (when input
                        (setf (wrapper-input op) (pushdown input)))
                    op)))))
    (pushdown ops)))

(defun push-predicate (predicate input)
  "Try to push PREDICATE into a scan of INPUT. Returns :PUSHED when
the filter is fully subsumed (the comparison is =, <= or >= and the
scan was narrowed), :NARROWED when the scan was narrowed but the
filter must stay (strict < or >), and NIL when nothing applied."
  (flet ((var-and-const (args)
           (let ((a (first args)) (b (second args)))
             (cond ((and (kairos/query/parser:variable-p a)
                         (not (kairos/query/parser:variable-p b)))
                    (values a b))
                   ((and (kairos/query/parser:variable-p b)
                         (not (kairos/query/parser:variable-p a)))
                    (values b a))
                   (t (values nil nil))))))
    (multiple-value-bind (var const)
        (var-and-const (rest predicate))
      (when (and var (member (first predicate) '(= < > <= >=)))
        (let ((scan (find-pushable-scan input var)))
          (when scan
            (let ((op (first predicate))
                  (attr (kairos/query/compiler:op-scan-attribute scan)))
              ;; The unbounded side of a one-sided range comes from the
              ;; attribute's statistics: the min/max of values present.
              (multiple-value-bind (lo hi exact-p)
                  (predicate-bounds op const attr)
                (when (and lo hi)
                  (setf (kairos/query/compiler:op-scan-index-type scan) :avet
                        (kairos/query/compiler:op-scan-v-min scan) lo
                        (kairos/query/compiler:op-scan-v-max scan) hi)
                  (if exact-p :pushed :narrowed))))))))))

(defun find-pushable-scan (op var)
  "The first scan in OP's tree that binds VAR as its value with a
constant attribute and a variable entity, or NIL. Those are the
scans an AVET range can narrow: the range constrains attribute and
value, so the entity must stay free and the attribute must be known."
  (cond ((null op) nil)
        ((kairos/query/compiler:op-scan-p op)
         (and (eq (kairos/query/compiler:op-scan-v-var op) var)
              (kairos/query/compiler:op-scan-attribute op)
              (kairos/query/parser:variable-p
               (kairos/query/compiler:op-scan-e-var op))
              op))
        ((kairos/query/compiler:op-join-p op)
         (or (find-pushable-scan
              (kairos/query/compiler:op-join-left op) var)
             (find-pushable-scan
              (kairos/query/compiler:op-join-right op) var)))
        (t (let ((input (wrapper-input op)))
             (and input (find-pushable-scan input var))))))

(defun predicate-bounds (op const attr)
  "The inclusive [LO, HI] scan bounds for the comparison (OP CONST) on
ATTR, and whether the comparison is exactly the range (EXACT-P).
The unbounded side of a one-sided comparison uses the attribute's
statistical min/max: the extremes of the values present. Returns NIL
bounds when the statistics are missing or of the wrong type."
  (let ((range (attribute-range *stats* attr)))
    (let ((min (and range (car range)))
          (max (and range (cdr range))))
    (case op
      ;; Equality: an exact point range.
      ((=) (values const const t))
      ;; Bounded above: the low side is the statistical min.
      ((< <=)
       (if (and (bound-comparable-p min const))
           (values min const (eq op '<=))
           (values nil nil nil)))
      ;; Bounded below: the high side is the statistical max.
      ((> >=)
       (if (and (bound-comparable-p max const))
           (values const max (eq op '>=))
           (values nil nil nil)))
      (otherwise (values nil nil nil))))))

(defun bound-comparable-p (bound const)
  "Whether BOUND (a statistical extreme) and CONST (the predicate's
constant) can serve as range bounds together: same comparable type."
  (or (and (numberp bound) (numberp const))
      (and (stringp bound) (stringp const))))

(defun plan-cost (plan stats)
  "Estimate the total cost of executing PLAN as a sum of per-operation
costs.  Used to compare alternative plans produced by REORDER-JOINS."
  (op-cost (kairos/query/compiler:query-plan-operations plan) stats))

(defun op-cost (op stats)
  "Estimate the cost of executing a single operation."
  (cond
    ((null op) 0)
    ((kairos/query/compiler:op-scan-p op)
     (estimate-cardinality op stats))
    ((kairos/query/compiler:op-join-p op)
     (+ (op-cost (kairos/query/compiler:op-join-left op) stats)
        (op-cost (kairos/query/compiler:op-join-right op) stats)
        (estimate-cardinality op stats)))
    ((kairos/query/compiler:op-filter-p op)
     (+ (op-cost (kairos/query/compiler:op-filter-input op) stats)
        (estimate-cardinality (kairos/query/compiler:op-filter-input op) stats)))
    ((kairos/query/compiler:op-project-p op)
     (op-cost (kairos/query/compiler:op-project-input op) stats))
    ((kairos/query/compiler:op-distinct-p op)
     (op-cost (kairos/query/compiler:op-distinct-input op) stats))
    ((kairos/query/compiler:op-sort-p op)
     (* 2 (op-cost (kairos/query/compiler:op-sort-input op) stats)))
    ((kairos/query/compiler:op-limit-p op)
     (op-cost (kairos/query/compiler:op-limit-input op) stats))
    (t 100)))
