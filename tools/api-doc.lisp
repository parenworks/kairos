;;;; tools/api-doc.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; A small introspection tool that walks Kairos's own packages and
;;;; writes an org reference of every exported symbol, with its
;;;; signature and docstring, to docs/API.org.  Running it regularly
;;;; surfaces exported symbols whose docstrings are thin or missing,
;;;; which is the point: it pressures the API toward being fully
;;;; self-documented.
;;;;
;;;; Usage, from the kairos project root, with the system already
;;;; buildable:
;;;;   sbcl --non-interactive \
;;;;     --eval '(require :asdf)' \
;;;;     --eval '(push #p"./" asdf:*central-registry*)' \
;;;;     --eval '(asdf:load-system "kairos")' \
;;;;     --load tools/api-doc.lisp \
;;;;     --eval '(kairos/tools/api-doc:generate)'

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

(defpackage #:kairos/tools/api-doc
  (:use #:cl)
  (:export #:generate))

(in-package #:kairos/tools/api-doc)

(defparameter *package-prefix* "KAIROS"
  "Only packages whose name begins with this prefix are documented.
This covers KAIROS itself and all KAIROS/* sub-packages.")

(defparameter *default-output* #p"docs/API.org"
  "Where GENERATE writes the reference when no path is supplied.")

(defparameter *category-order*
  '((:class             . "Classes")
    (:condition         . "Conditions")
    (:generic-function  . "Generic functions")
    (:function          . "Functions")
    (:macro             . "Macros")
    (:struct            . "Structures")
    (:variable          . "Variables")
    (:constant          . "Constants"))
  "The categories emitted per package, in the order they appear.
Structures are included because Kairos uses DEFSTRUCT heavily for
datoms, segments, query plans, and other value types.")

(defun documented-packages (&optional (prefix *package-prefix*))
  "Return Kairos's own packages, sorted by name, excluding test and
tool packages.  Tests are excluded because the reference documents the
public API, not the suite that exercises it.  Tool packages are
excluded because they are developer utilities, not user API."
  (sort
   (remove-if-not
    (lambda (package)
      (let ((name (package-name package)))
        (and (uiop:string-prefix-p prefix name)
             (not (search "/TESTS/" name))
             (not (uiop:string-suffix-p "/TESTS" name))
             (not (search "/TOOLS/" name))
             (not (uiop:string-suffix-p "/TOOLS/API-DOC" name)))))
    (list-all-packages))
   #'string< :key #'package-name))

(defun external-symbols (package)
  "Return PACKAGE's external symbols, sorted by symbol name."
  (let ((symbols '()))
    (do-external-symbols (symbol package)
      (push symbol symbols))
    (sort symbols #'string< :key #'symbol-name)))

(defun classify (symbol)
  "Classify SYMBOL into one API category keyword, or NIL when it fits
none.  Categories are mutually exclusive and tested in a deliberate
order so that, for example, a macro is not also reported as a
function, and a struct is not also reported as a class."
  (cond
    ((and (fboundp symbol) (macro-function symbol)) :macro)
    ((and (fboundp symbol)
          (typep (fdefinition symbol) 'generic-function)) :generic-function)
    ((fboundp symbol) :function)
    ((and (find-class symbol nil)
          (subtypep symbol 'condition)) :condition)
    ((and (find-class symbol nil)
          (subtypep symbol 'structure-object)) :struct)
    ((find-class symbol nil) :class)
    ((and (boundp symbol) (constantp symbol)) :constant)
    ((boundp symbol) :variable)
    (t nil)))

(defun render-lambda-list (form)
  "Render FORM as a lambda-list string, showing symbols by name only.
Argument and operator names print without package qualifiers, keywords
keep their leading colon, and other literals print readably."
  (with-output-to-string (out)
    (labels ((render (x)
               (cond
                 ((keywordp x)
                  (format out ":~A" (string-downcase (symbol-name x))))
                 ((symbolp x)
                  (write-string (string-downcase (symbol-name x)) out))
                 ((consp x)
                  (write-char #\( out)
                  (loop for (item . rest) on x do
                    (render item)
                    (when rest (write-char #\Space out)))
                  (write-char #\) out))
                 (t (format out "~(~S~)" x)))))
      (render form))))

(defun signature-string (symbol kind)
  "Return a lowercase lambda-list string for SYMBOL, or NIL when
inapplicable.  For structures, returns the constructor name and
arguments if discoverable."
  (case kind
    ((:function :macro :generic-function)
     (handler-case
         (render-lambda-list
          (cons symbol (sb-introspect:function-lambda-list symbol)))
       (error ()
         (string-downcase (symbol-name symbol)))))
    (:struct
     (handler-case
         (let ((constructor
                (find-symbol (concatenate 'string "MAKE-"
                                          (symbol-name symbol))
                             (symbol-package symbol))))
           (when constructor
             (render-lambda-list
              (cons constructor
                    (sb-introspect:function-lambda-list constructor)))))
       (error () nil)))
    (t nil)))

(defun docstring-for (symbol kind)
  "Return SYMBOL's docstring for its KIND, or NIL when there is none.
For structures, tries the structure type docstring first, then the
type documentation."
  (case kind
    ((:function :macro :generic-function) (documentation symbol 'function))
    ((:class :condition)                  (documentation (find-class symbol) t))
    (:struct
     (or (documentation symbol 'structure)
         (documentation symbol 'type)))
    ((:variable :constant)                (documentation symbol 'variable))))

(defun write-symbol (stream symbol kind)
  "Write one symbol's entry: a heading, its signature, and its
docstring.  An exported symbol with no docstring is marked so the gap
is visible."
  (format stream "~&*** =~A=~%" (string-downcase (symbol-name symbol)))
  (let ((signature (signature-string symbol kind)))
    (when signature
      (format stream "~%: ~A~%" signature)))
  (let ((docstring (docstring-for symbol kind)))
    (if docstring
        (format stream "~%~A~%" docstring)
        (format stream "~%/Undocumented: this exported symbol needs a docstring./~%"))))

(defun write-package (stream package)
  "Write one package section, grouping its exported symbols by category."
  (format stream "~%* Package =~A=~%" (string-downcase (package-name package)))
  (let ((symbols (external-symbols package))
        (by-kind (make-hash-table)))
    (if (null symbols)
        (format stream "~%(no exported symbols)~%")
        (progn
          (dolist (symbol symbols)
            (let ((kind (classify symbol)))
              (when kind
                (push symbol (gethash kind by-kind)))))
          (loop for (kind . heading) in *category-order*
                for members = (nreverse (gethash kind by-kind))
                when members do
                  (format stream "~%** ~A~%" heading)
                  (dolist (symbol members)
                    (write-symbol stream symbol kind)))))))

(defun generate (&optional (output *default-output*))
  "Walk Kairos's packages and write an org API reference to OUTPUT.
The Kairos system must already be loaded so its packages exist to be
introspected.  Returns the truename of the written file."
  (with-open-file (stream output :direction :output
                                 :if-exists :supersede
                                 :if-does-not-exist :create)
    (format stream "#+title: Kairos API Reference~%")
    (format stream "#+startup: showall~%~%")
    (format stream "This file is generated by =tools/api-doc.lisp=. Do not edit it~%")
    (format stream "by hand; run the generator to refresh it. Entries marked~%")
    (format stream "/Undocumented/ are exported symbols that still need a docstring.~%~%")
    (format stream "* Architecture overview~%~%")
    (format stream "Kairos is organised as a tree of packages, each owning one~%")
    (format stream "architectural layer:~%~%")
    (format stream "- =kairos= :: public API (re-exports from =kairos/api=)~%")
    (format stream "- =kairos/api= :: user-facing functions and macros~%")
    (format stream "- =kairos/datom= :: EAV tuple model and encoding~%")
    (format stream "- =kairos/schema= :: attribute and schema definitions~%")
    (format stream "- =kairos/conditions= :: error conditions and restarts~%")
    (format stream "- =kairos/cache= :: LRU segment cache~%")
    (format stream "- =kairos/crypto= :: AES-256-CTR + HMAC-SHA256 authenticated encryption~%")
    (format stream "- =kairos/storage/block= :: content-addressed block store~%")
    (format stream "- =kairos/storage/segment= :: immutable index segments~%")
    (format stream "- =kairos/storage/wal= :: write-ahead log~%")
    (format stream "- =kairos/storage/btree= :: persistent B-trees~%")
    (format stream "- =kairos/index/eavt= :: EAVT index (entity-first)~%")
    (format stream "- =kairos/index/aevt= :: AEVT index (attribute-first)~%")
    (format stream "- =kairos/index/avet= :: AVET index (value lookup)~%")
    (format stream "- =kairos/index/vaet= :: VAET index (reverse refs)~%")
    (format stream "- =kairos/transactor= :: single-writer transaction engine~%")
    (format stream "- =kairos/peer= :: in-process reader with cache~%")
    (format stream "- =kairos/wire= :: TLS wire protocol with authentication~%")
    (format stream "- =kairos/checkpoint= :: WAL compaction via checkpointing~%")
    (format stream "- =kairos/query/parser= :: Datalog query parser~%")
    (format stream "- =kairos/query/rules= :: rule storage and expansion~%")
    (format stream "- =kairos/query/compiler= :: Datalog to join plan~%")
    (format stream "- =kairos/query/planner= :: join ordering and cost estimation~%")
    (format stream "- =kairos/query/executor= :: plan execution against a database~%")
    (dolist (package (documented-packages))
      (write-package stream package)))
  (truename output))
