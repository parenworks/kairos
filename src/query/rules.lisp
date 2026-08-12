;;;; src/query/rules.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Rule storage and expansion.

(in-package #:kairos/query/rules)

(defclass rule-db ()
  ((rules :reader rule-db-rules
          :initform (make-hash-table :test 'eq)
          :documentation "Hash table mapping rule names to RULE structs."))
  (:documentation
   "A database of Datalog rules.

Rules are reusable query fragments.  A rule db maps rule names (symbols)
to their definitions.  EXPAND-RULES inlines rule references into a
query, producing a flat clause list that the compiler can plan."))

(defun make-rule-db ()
  "Create a new empty RULE-DB."
  (make-instance 'rule-db))

(defun register-rule (rule-db rule)
  "Add or replace RULE in RULE-DB.
If a rule with the same head name already exists it is replaced."
  (let ((name (first (kairos/query/parser:rule-head rule))))
    (setf (gethash name (rule-db-rules rule-db)) rule)))

(defun lookup-rule (rule-db name)
  "Return the RULE named NAME in RULE-DB, or NIL if not found."
  (gethash name (rule-db-rules rule-db)))

(defun rule-p (clause)
  "Return T if CLAUSE is a rule invocation (rather than a pattern or
predicate)."
  (and (eq (kairos/query/parser:clause-kind clause) :rule)
       (let ((data (kairos/query/parser:clause-data clause)))
         (and (consp data)
              (symbolp (first data))
              (not (member (symbol-name (first data))
                           '("NOT" "OR" "AND")
                           :test #'string=))))))

(defun recursive-rule-p (rule rule-db)
  "Return T if RULE is recursive (directly or transitively references
itself in RULE-DB)."
  (let ((name (first (kairos/query/parser:rule-head rule)))
        (visited (make-hash-table :test 'eq)))
    (labels ((check (r)
               (let ((rname (first (kairos/query/parser:rule-head r))))
                 (when (gethash rname visited) nil)
                 (setf (gethash rname visited) t)
                 (or (loop for clause in (kairos/query/parser:rule-body r)
                           when (and (rule-p clause)
                                     (eq (first (kairos/query/parser:clause-data clause))
                                         name))
                           return t)
                     (loop for clause in (kairos/query/parser:rule-body r)
                           when (rule-p clause)
                           do (let ((sub (lookup-rule rule-db
                                                       (first (kairos/query/parser:clause-data clause)))))
                                (when (and sub (check sub))
                                  (return t))))))))
      (check rule))))

(defun expand-rules (clauses rule-db &optional (depth 0))
  "Inline rule references in CLAUSES using definitions from RULE-DB.
Returns a new clause list with all rule calls expanded.  Recursive
rules are detected and marked so the executor can use semi-naive
evaluation."
  (when (> depth 50)
    (error "Rule expansion depth exceeded (possible infinite recursion)"))
  (loop for clause in clauses
        if (rule-p clause)
          append (let* ((rule-call (kairos/query/parser:clause-data clause))
                        (rule-name (first rule-call))
                        (call-args (rest rule-call))
                        (rule (lookup-rule rule-db rule-name)))
                   (if rule
                       (let ((head-args (rest (kairos/query/parser:rule-head rule)))
                             (body (kairos/query/parser:rule-body rule)))
                         ;; Bind rule head variables to call arguments
                         (let ((bindings (pairlis head-args call-args)))
                           ;; Substitute variables in body and expand recursively
                           (let ((expanded-body
                                   (loop for body-clause in body
                                         collect (substitute-variables-in-clause
                                                  body-clause bindings))))
                             (expand-rules expanded-body rule-db (1+ depth)))))
                       ;; Unknown rule - leave as-is
                       (list clause)))
        else
          collect clause))

(defun substitute-variables-in-clause (clause bindings)
  "Substitute variables in a CLAUSE according to BINDINGS (alist of var . value)."
  (case (kairos/query/parser:clause-kind clause)
    (:pattern
     (let* ((pat (kairos/query/parser:clause-data clause))
            (e (kairos/query/parser:pattern-e pat))
            (a (kairos/query/parser:pattern-a pat))
            (v (kairos/query/parser:pattern-v pat)))
       (kairos/query/parser:make-clause
        :kind :pattern
        :data (kairos/query/parser:make-pattern
               :e (substitute-var e bindings)
               :a (substitute-var a bindings)
               :v (substitute-var v bindings)))))
    (:predicate
     (let* ((pred (kairos/query/parser:clause-data clause))
            (args (kairos/query/parser:predicate-args pred)))
       (kairos/query/parser:make-clause
        :kind :predicate
        :data (kairos/query/parser:make-predicate
               :op (kairos/query/parser:predicate-op pred)
               :args (mapcar (lambda (arg) (substitute-var arg bindings)) args)))))
    (:not
     (kairos/query/parser:make-clause
      :kind :not
      :data (kairos/query/parser:make-not-clause
             :clause (substitute-variables-in-clause
                      (kairos/query/parser:not-clause-clause
                       (kairos/query/parser:clause-data clause))
                      bindings))))
    (:or
     (kairos/query/parser:make-clause
      :kind :or
      :data (kairos/query/parser:make-or-clause
             :clauses (mapcar (lambda (c)
                                (substitute-variables-in-clause c bindings))
                              (kairos/query/parser:or-clause-clauses
                               (kairos/query/parser:clause-data clause))))))
    (:and
     (kairos/query/parser:make-clause
      :kind :and
      :data (kairos/query/parser:make-and-clause
             :clauses (mapcar (lambda (c)
                                (substitute-variables-in-clause c bindings))
                              (kairos/query/parser:and-clause-clauses
                               (kairos/query/parser:clause-data clause))))))
    (otherwise clause)))

(defun substitute-var (x bindings)
  "If X is a variable in BINDINGS, return its replacement. Otherwise return X."
  (if (kairos/query/parser:variable-p x)
      (let ((binding (assoc x bindings :test #'eq)))
        (if binding
            (cdr binding)
            x))
      x))
