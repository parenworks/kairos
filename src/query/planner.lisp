;;;; src/query/planner.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Query planner: join ordering and cost estimation.

(in-package #:kairos/query/planner)

(defstruct query-stats
  "Statistics about indexed attributes, used for cost estimation.

Slots:
  attribute-cardinality - Estimated number of datoms per attribute.
  unique-attributes      - Set of attributes known to be unique.
  total-datoms           - Total datom count in the database."
  (attribute-cardinality (make-hash-table :test 'eq))
  (unique-attributes (make-hash-table :test 'eq))
  (total-datoms 0 :type (unsigned-byte 64)))

(defparameter *stats* nil
  "Current query statistics, bound dynamically during planning.
When NIL, the planner uses default heuristics (all attributes equally
selective).")

(defun optimize-plan (plan &optional stats)
  "Optimize a QUERY-PLAN by reordering joins and pushing down filters.

Returns a new plan with the same semantics but (hopefully) lower
execution cost.  The optimization strategy is:
  1. Push filters as deep into the plan as possible.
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
all datoms.  Lower is better (more selective)."
  (if (kairos/query/compiler:op-scan-p op)
      (let ((total (if stats (query-stats-total-datoms stats) 1000))
            (attr (kairos/query/compiler:op-scan-attribute op)))
        (if attr
            (let ((card (if stats
                            (gethash attr (query-stats-attribute-cardinality stats))
                            nil)))
              (if card
                  (/ card (max 1 total))
                  0.1))  ; default: 10% for attribute-bound scans
            1.0))  ; full scan
      1.0))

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
               0.5)))
    ((kairos/query/compiler:op-project-p op)
     (estimate-cardinality (kairos/query/compiler:op-project-input op) stats))
    ((kairos/query/compiler:op-distinct-p op)
     (estimate-cardinality (kairos/query/compiler:op-distinct-input op) stats))
    (t 100)))

(defun reorder-joins (plan stats)
  "Reorder joins in PLAN using a greedy most-selective-first heuristic.
Returns a new plan with joins reordered.  The heuristic is:
  1. Start with the most selective scan.
  2. At each step, join with the scan that shares the most bound
     variables and has the lowest estimated cardinality."
  (declare (ignore stats))
  ;; For now, just return the plan as-is.
  ;; A full implementation would extract all scans, sort by selectivity,
  ;; and rebuild the join tree.
  plan)

(defun push-down-filters (plan)
  "Move OP-FILTER operations as deep into PLAN as possible, so that
filtering happens early rather than on large intermediate results."
  ;; For now, filters are already applied after joins in the compiler.
  ;; A full implementation would push them into the join tree.
  (declare (ignore plan))
  plan)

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
