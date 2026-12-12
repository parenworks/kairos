;;;; tests/export.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Tests for the DuckDB export bridge.

(in-package #:kairos/tests/export)

(def-suite :kairos/export
  :description "DuckDB export bridge tests."
  :in :kairos)

(in-suite :kairos/export)

(defun make-export-schema ()
  "Schema for export tests."
  (make-schema
   (make-instance 'attribute
     :name :person/name :type +type-string+
     :cardinality +card-one+)
   (make-instance 'attribute
     :name :person/age :type +type-integer+
     :cardinality +card-one+)
   (make-instance 'attribute
     :name :person/tags :type +type-string+
     :cardinality +card-many+)))

(defun make-export-db ()
  "A transactor with export test data."
  (let ((tx (make-transactor
             :schema (make-export-schema))))
    (transact
     tx (list (make-datom 1 :person/name "Alice")
              (make-datom 1 :person/age 30)
              (make-datom 1 :person/tags "admin")))
    (transact
     tx (list (make-datom 2 :person/name "Bob")
              (make-datom 2 :person/age 25)
              (make-datom 2 :person/tags "ops")
              (make-datom 2 :person/tags "remote")))
    tx))

(defun read-csv-file (path)
  "Read PATH's lines as a list of strings (test-level reading only:
no field parsing, the tests use simple values)."
  (with-open-file (stream path :direction :input)
    (loop for line = (read-line stream nil nil)
          while line
          collect line)))

(test csv-field-escaping
  "CSV fields escape commas, quotes, and newlines; numbers and
booleans render bare; NIL is empty."
  (is (string= "plain" (kairos/export::csv-field "plain")))
  (is (string= "\"has,comma\"" (kairos/export::csv-field "has,comma")))
  (is (string= "\"say \"\"hi\"\"\""
               (kairos/export::csv-field "say \"hi\"")))
  (is (string= "42" (kairos/export::csv-field 42)))
  (is (string= "true" (kairos/export::csv-field t)))
  (is (string= "" (kairos/export::csv-field nil))))

(test export-datoms-csv-shape
  "The datoms table writes one row per visible datom plus the header."
  (let* ((tx (make-export-db))
         (path "/tmp/test-export-datoms.csv"))
    (uiop:delete-file-if-exists path)
    (export-datoms-csv
     (transactor-db tx) path)
    (let ((lines (read-csv-file path)))
      ;; Header + 3 (Alice) + 4 (Bob) rows.
      (is (= 8 (length lines)))
      (is (string= "entity,attribute,value,tx,added" (first lines)))
      (is (search "1,person/name,Alice,1,true" (second lines))))
    (uiop:delete-file-if-exists path)))

(test export-entities-csv-pivot
  "The entities table pivots: one row per entity, one column per
attribute, slashes to underscores, card-many values joined."
  (let* ((tx (make-export-db))
         (path "/tmp/test-export-entities.csv"))
    (uiop:delete-file-if-exists path)
    (export-entities-csv
     (transactor-db tx) path)
    (let ((lines (read-csv-file path)))
      (is (= 3 (length lines)))
      (is (string= "entity,person_age,person_name,person_tags"
                   (first lines)))
      ;; Columns are attribute-sorted: age, name, tags.
      (is (string= "1,30,Alice,admin" (second lines)))
      (is (equal "2,25,Bob,ops; remote" (third lines))))
    (uiop:delete-file-if-exists path)))

(test history-pivot-is-value-order-independent
  (let ((tx (make-export-db)))
    (transact tx (list (make-datom 2 :person/name "Amy")
                       (make-datom 2 :person/tags "ops" 0 nil)))
    (uiop:with-temporary-file (:pathname path :type "csv")
      (export-entities-csv (db-history (transactor-db tx)) path)
      (is (equal "2,25,Amy,remote" (third (read-csv-file path)))))))

(test export-as-of-basis
  "THE differentiator: exporting a DB-AS-OF basis materializes the
data as it stood at that transaction. Alice's rename in tx 3 is
absent from an as-of tx 2 export."
  (let ((tx (make-export-db)))
    ;; tx 3: rename Alice.
    (transact
     tx (list (make-datom 1 :person/name "Alice" 0 nil)
              (make-datom 1 :person/name "Alicia")))
    (let* ((as-of (db-as-of (transactor-db tx) 2))
           (path "/tmp/test-export-asof.csv"))
      (uiop:delete-file-if-exists path)
      (export-entities-csv as-of path)
      (let ((lines (read-csv-file path)))
        (is (string= "1,30,Alice,admin" (second lines))))
      (uiop:delete-file-if-exists path))))

(test export-duckdb-handles-missing-cli
  "EXPORT-DUCKDB without the CLI still writes the CSVs and returns
the command to finish the import."
  (let* ((tx (make-export-db))
         (path "/tmp/test-export-bridge/test.db")
         (dir "/tmp/test-export-bridge/"))
    (uiop:delete-directory-tree (pathname dir) :if-does-not-exist :ignore :validate (lambda (p) (search "/tmp/test-export" (namestring p))))
    (multiple-value-bind (result status)
        (export-duckdb
         (transactor-db tx) path
         :csv-directory dir)
      (is (equal (pathname path) (pathname result)))
      ;; CSVs are there whatever the CLI situation.
      (is-true (probe-file (merge-pathnames "kairos-datoms.csv" dir)))
      (is-true (probe-file (merge-pathnames "kairos-entities.csv" dir)))
      ;; With the CLI: a database file exists. Without: the command.
      (if (duckdb-cli-p)
          (is-true (probe-file path))
          (is-true (search "duckdb" (princ-to-string status)))))
    (uiop:delete-directory-tree (pathname dir) :if-does-not-exist :ignore :validate (lambda (p) (search "/tmp/test-export" (namestring p))))))

(test export-duckdb-roundtrip
  "With the DuckDB CLI installed, the exported database answers
queries over both tables. Skipped when the CLI is absent."
  (if (not (duckdb-cli-p))
      (5am:skip "DuckDB CLI not installed")
      (let* ((tx (make-export-db))
             (dir "/tmp/test-export-roundtrip/")
             (path "/tmp/test-export-roundtrip/export.duckdb"))
        (uiop:delete-directory-tree (pathname dir) :if-does-not-exist :ignore :validate (lambda (p) (search "/tmp/test-export" (namestring p))))
        (export-duckdb
         (transactor-db tx) path
         :csv-directory dir)
        ;; Query it back through the CLI.
        (let ((out (uiop:run-program
                    (list "duckdb" (namestring path) "-noheader" "-list" "-c"
                          "SELECT person_age FROM entities WHERE person_name = 'Alice'")
                    :output :string)))
          (is (string= "30" (string-trim '(#\Newline #\Space) out))))
        (let ((out (uiop:run-program
                    (list "duckdb" (namestring path) "-noheader" "-list" "-c"
                          "SELECT count(*) FROM datoms")
                    :output :string)))
          (is (string= "7" (string-trim '(#\Newline #\Space) out))))
        (uiop:delete-directory-tree (pathname dir) :if-does-not-exist :ignore :validate (lambda (p) (search "/tmp/test-export" (namestring p)))))))
