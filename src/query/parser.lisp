;;;; src/query/parser.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Datalog query parser.

(in-package #:kairos/query/parser)

(defstruct query
  "A parsed Datalog query.

Slots:
  find     - List of variables and aggregates to return.
  where    - List of clauses to satisfy.
  with     - Variables to keep but not return.
  in       - Input variables bound at execution time.
  limit    - Maximum number of result rows, or NIL for unlimited.
  offset   - Number of rows to skip.
  order-by - Ordering specification."
  (find nil  :type list)
  (where nil :type list)
  (with nil  :type list)
  (in nil    :type list)
  (limit nil :type (or null unsigned-byte))
  (offset 0  :type unsigned-byte)
  (order-by nil :type list))

(defstruct clause
  "A single Datalog clause.

Slots:
  kind - One of :PATTERN, :PREDICATE, :NOT, :OR, :AND.
  data - Clause payload; structure depends on KIND."
  (kind :pattern :type keyword)
  (data nil))

(defstruct pattern
  "A Datalog pattern clause: (entity attribute value).

Slots:
  e - Entity: variable, constant integer, or NIL (wildcard).
  a - Attribute: keyword or variable.
  v - Value: variable or constant."
  (e nil)
  (a nil)
  (v nil))

(defstruct predicate
  "A Datalog predicate clause: (op . args).

Slots:
  op   - Predicate operator (e.g. :<, :>, :=, :<=, :>=, :not=, :re-match).
  args - Arguments (variables or constants)."
  (op nil :type symbol)
  (args nil :type list))

(defstruct not-clause
  "A negation clause: (not clause).
The sub-clause must be a pattern or conjunction."
  (clause nil))

(defstruct or-clause
  "A disjunction clause: (or clause...).
Each sub-clause is itself a clause."
  (clauses nil :type list))

(defstruct and-clause
  "A conjunction clause: (and clause...).
Used for explicit grouping; usually implicit in the where list."
  (clauses nil :type list))

(defstruct rule
  "A Datalog rule definition.

Slots:
  head - Head: (rule-name . variables).
  body - Body: list of CLAUSEs."
  (head nil :type list)
  (body nil :type list))

(defun variable-p (sym)
  "Return T if SYM is a Datalog variable (a symbol starting with '?')."
  (and (symbolp sym)
       (let ((name (symbol-name sym)))
         (and (> (length name) 0)
              (char= (char name 0) #\?)))))

(defun constant-p (x)
  "Return T if X is a Datalog constant (not a variable)."
  (not (variable-p x)))

(defun parse-query (form)
  "Parse a Datalog query s-expression into a QUERY struct.

The query syntax is s-expression based:

  (q :select (?name ?email)
     :where ((?p :person/name ?name)
             (?p :person/email ?email))
     :in (?search-term)
     :limit 100)

Supported keys:
  :select   - list of return variables (required)
  :where    - list of clauses (required)
  :with     - variables to keep but not return
  :in       - input variables bound at execution time
  :limit    - max rows to return
  :offset   - rows to skip
  :order-by - ordering specification

Signals QUERY-PARSE-ERROR with the offending form and a reason if the
query is malformed."
  (unless (and (consp form)
               (symbolp (first form))
               (string= (symbol-name (first form)) "Q"))
    (error 'query-parse-error :form form :reason "Query must start with (q ...)"))
  (let ((rest (rest form))
        (find nil)
        (where nil)
        (with nil)
        (in nil)
        (limit nil)
        (offset 0)
        (order-by nil))
    ;; Parse keyword arguments
    (loop while rest
          for key = (first rest)
          for val = (second rest)
          do
             (case key
               (:select
                (setf find (parse-find-list val))
                (setf rest (cddr rest)))
               (:where
                (setf where (parse-where-clauses val))
                (setf rest (cddr rest)))
               (:with
                (setf with val)
                (setf rest (cddr rest)))
               (:in
                (setf in val)
                (setf rest (cddr rest)))
               (:limit
                (setf limit val)
                (setf rest (cddr rest)))
               (:offset
                (setf offset val)
                (setf rest (cddr rest)))
               (:order-by
                (setf order-by val)
                (setf rest (cddr rest)))
               (otherwise
                (error 'query-parse-error :form form
                       :reason (format nil "Unknown query key: ~A" key)))))
    (unless find
      (error 'query-parse-error :form form :reason "Missing :select clause"))
    (unless where
      (error 'query-parse-error :form form :reason "Missing :where clause"))
    (make-query :find find :where where :with with :in in
                :limit limit :offset offset :order-by order-by)))

(defun parse-find-list (form)
  "Parse the :select list. Each element is a variable or aggregate."
  (unless (listp form)
    (error 'query-parse-error :form form :reason ":select must be a list"))
  (mapcar (lambda (elem)
            (if (and (consp elem) (member (first elem) '(:count :sum :min :max :avg)))
                ;; Aggregate: (:count ?var) or (:sum ?amount)
                elem
                elem))
          form))

(defun parse-where-clauses (form)
  "Parse the :where clause list into a list of CLAUSE structs."
  (unless (listp form)
    (error 'query-parse-error :form form :reason ":where must be a list"))
  (mapcar #'parse-clause form))

(defun parse-clause (form)
  "Parse a single clause s-expression into a CLAUSE struct."
  (cond
    ;; Pattern: (?e :attr ?v) or (?e :attr "value")
    ((and (consp form) (or (variable-p (first form))
                           (integerp (first form))
                           (null (first form))))
     (make-clause :kind :pattern :data (parse-pattern form)))
    ;; Negation: (not clause)
    ((and (consp form) (symbolp (first form))
          (string= (symbol-name (first form)) "NOT"))
     (make-clause :kind :not :data (make-not-clause
                                     :clause (parse-clause (second form)))))
    ;; Disjunction: (or clause...)
    ((and (consp form) (symbolp (first form))
          (string= (symbol-name (first form)) "OR"))
     (make-clause :kind :or :data (make-or-clause
                                    :clauses (mapcar #'parse-clause (rest form)))))
    ;; Conjunction: (and clause...)
    ((and (consp form) (symbolp (first form))
          (string= (symbol-name (first form)) "AND"))
     (make-clause :kind :and :data (make-and-clause
                                     :clauses (mapcar #'parse-clause (rest form)))))
    ;; Predicate: (op . args) where op is a comparison or function
    ((and (consp form) (symbolp (first form))
          (member (symbol-name (first form))
                  '("<" ">" "=" "<=" ">=" "NOT=" "RE-MATCH" "LIKE")
                  :test #'string=))
     (make-clause :kind :predicate
                  :data (make-predicate :op (first form) :args (rest form))))
    ;; Rule invocation: (rule-name . args)
    ((and (consp form) (symbolp (first form)))
     (make-clause :kind :rule :data form))
    (t
     (error 'query-parse-error :form form
            :reason (format nil "Cannot parse clause: ~A" form)))))

(defun parse-pattern (form)
  "Parse a pattern clause (?e :attr ?v) into a PATTERN struct."
  (unless (and (consp form) (= (length form) 3))
    (error 'query-parse-error :form form
           :reason "Pattern must be (entity attribute value)"))
  (make-pattern :e (first form) :a (second form) :v (third form)))

(defun parse-rule (form)
  "Parse a rule definition s-expression into a RULE struct.

Rule syntax:

  (defrule (ancestor ?a ?d)
    (or (parent ?a ?d)
        (and (parent ?a ?x)
             (ancestor ?x ?d))))

Signals QUERY-PARSE-ERROR on malformed rules."
  (unless (and (consp form)
               (symbolp (first form))
               (string= (symbol-name (first form)) "DEFRULE"))
    (error 'query-parse-error :form form :reason "Rule must start with (defrule ...)"))
  (let ((head (second form))
        (body (cddr form)))
    (unless (and (consp head) (symbolp (first head)))
      (error 'query-parse-error :form form
             :reason "Rule head must be (rule-name . variables)"))
    (make-rule :head head :body (mapcar #'parse-clause body))))

(defun collect-variables (query)
  "Return a list of all variables used in QUERY (find, where, with, in)."
  (remove-duplicates
   (append (remove-if-not #'variable-p (query-find query))
           (loop for clause in (query-where query)
                 append (collect-clause-variables clause))
           (query-with query)
           (query-in query))
   :test #'eq))

(defun collect-clause-variables (clause)
  "Return all variables in a CLAUSE."
  (case (clause-kind clause)
    (:pattern
     (with-slots (e a v) (clause-data clause)
       (remove nil (list (if (variable-p e) e nil)
                         (if (variable-p a) a nil)
                         (if (variable-p v) v nil)))))
    (:predicate
     (remove-if-not #'variable-p (predicate-args (clause-data clause))))
    (:not
     (collect-clause-variables (not-clause-clause (clause-data clause))))
    (:or
     (loop for c in (or-clause-clauses (clause-data clause))
           append (collect-clause-variables c)))
    (:and
     (loop for c in (and-clause-clauses (clause-data clause))
           append (collect-clause-variables c)))
    (:rule
     (remove-if-not #'variable-p (rest (clause-data clause))))
    (otherwise nil)))

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'query-find 'function)
      "Return the list of :SELECT variables in QUERY - the variables to return as result columns.")

(setf (documentation 'query-where 'function)
      "Return the list of CLAUSE structs in QUERY's :WHERE clause.")

(setf (documentation 'query-with 'function)
      "Return the list of :WITH variables in QUERY - variables to bind but not return.")

(setf (documentation 'query-in 'function)
      "Return the list of :IN variables in QUERY - external input variables.")

(setf (documentation 'query-limit 'function)
      "Return the maximum number of rows to return from QUERY, or NIL for unlimited.")

(setf (documentation 'query-offset 'function)
      "Return the number of rows to skip from the start of QUERY's results.")

(setf (documentation 'query-order-by 'function)
      "Return the :ORDER-BY specification of QUERY, or NIL if unspecified.")

(setf (documentation 'clause-kind 'function)
      "Return the kind keyword of CLAUSE: :PATTERN, :PREDICATE, :NOT, :OR, :AND, or :RULE.")

(setf (documentation 'clause-data 'function)
      "Return the data payload of CLAUSE - a PATTERN, PREDICATE, NOT-CLAUSE, OR-CLAUSE, AND-CLAUSE, or raw form for rules.")

(setf (documentation 'make-clause 'function)
      "Create a CLAUSE struct with the given KIND and DATA.")

(setf (documentation 'pattern-e 'function)
      "Return the entity slot of PATTERN - a variable, integer, or NIL.")

(setf (documentation 'pattern-a 'function)
      "Return the attribute slot of PATTERN - a keyword or variable.")

(setf (documentation 'pattern-v 'function)
      "Return the value slot of PATTERN - a constant or variable.")

(setf (documentation 'make-pattern 'function)
      "Create a PATTERN struct with entity E, attribute A, and value V.")

(setf (documentation 'predicate-op 'function)
      "Return the operator symbol of PREDICATE (e.g. <, >, =, NOT=, RE-MATCH, LIKE).")

(setf (documentation 'predicate-args 'function)
      "Return the argument list of PREDICATE - variables and/or constants.")

(setf (documentation 'make-predicate 'function)
      "Create a PREDICATE struct with operator OP and arguments ARGS.")

(setf (documentation 'not-clause-clause 'function)
      "Return the negated CLAUSE inside a NOT-CLAUSE.")

(setf (documentation 'make-not-clause 'function)
      "Create a NOT-CLAUSE wrapping the given CLAUSE.")

(setf (documentation 'or-clause-clauses 'function)
      "Return the list of alternative CLAUSEs in an OR-CLAUSE.")

(setf (documentation 'make-or-clause 'function)
      "Create an OR-CLAUSE with the given list of CLAUSEs.")

(setf (documentation 'and-clause-clauses 'function)
      "Return the list of conjunct CLAUSEs in an AND-CLAUSE.")

(setf (documentation 'make-and-clause 'function)
      "Create an AND-CLAUSE with the given list of CLAUSEs.")

(setf (documentation 'rule-head 'function)
      "Return the head of RULE - a list (rule-name . variables) naming the rule and its formal parameters.")

(setf (documentation 'rule-body 'function)
      "Return the body of RULE - a list of CLAUSE structs that define the rule's logic.")
