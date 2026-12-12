;;;; src/export.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; The DuckDB export bridge: materialize a basis (current, as-of,
;;;; since, or history) into CSV files and, when the DuckDB CLI is
;;;; available, into a DuckDB database file that BI tools can open.
;;;;
;;;; Two tables are exported:
;;;;   datoms   - the faithful dump: entity, attribute, value, tx, added
;;;;   entities - the wide pivot BI tools want: one row per entity, one
;;;;              column per attribute (slash in attribute names becomes
;;;;              underscore in column names; card-many values join with
;;;;              "; "). Retracted attributes carry no cell.
;;;;
;;;; Every export runs through the view layer, so a DB-AS-OF basis
;;;; exports "the data as it stood at that transaction" and DB-HISTORY
;;;; includes retracted values in the datoms table.

(in-package #:kairos/export)

;; ── CSV writing ──

(defun csv-field (value)
  "Render VALUE as one CSV field: numbers and booleans unquoted,
strings quoted when they contain commas, quotes, or newlines (with
internal quotes doubled). NIL renders as an empty field."
  (cond ((null value) "")
        ((eq value t) "true")
        ((eq value :false) "false")
        ((integerp value) (format nil "~D" value))
        ((floatp value) (format nil "~S" value))
        ((stringp value)
         (if (some (lambda (ch) (member ch '(#\, #\" #\Newline #\Return)))
                   value)
             (with-output-to-string (out)
               (write-char #\" out)
               (loop for ch across value
                     do (when (char= ch #\") (write-char #\" out))
                        (write-char ch out))
               (write-char #\" out))
             value))
        ((symbolp value) (csv-field (string-downcase (symbol-name value))))
        ((vectorp value)
         ;; Bytes: hex, so the dump is total and restorable.
         (with-output-to-string (out)
           (loop for b across value
                 do (format out "~2,'0X" b))))
        (t (princ-to-string value))))

(defun write-csv-row (stream fields)
  "Write FIELDS as one CSV line to STREAM."
  (write-string (format nil "~{~A~^,~}" fields) stream)
  (terpri stream))

(defun datom-csv-fields (datom)
  "The datoms-table row for DATOM."
  (list (kairos/datom:datom-e datom)
        (csv-field (string-downcase (symbol-name (kairos/datom:datom-a datom))))
        (csv-field (kairos/datom:datom-v datom))
        (kairos/datom:datom-tx datom)
        (if (kairos/datom:datom-added-p datom) "true" "false")))

(defun visible-datoms (db)
  "Every datom visible in DB (a basis or basis-view), in EAVT order:
the view layer does the time-travel filtering."
  (kairos/transactor:view-scan-datoms db))

(defun attribute-order (datoms)
  "The sorted, distinct attribute names of DATOMS."
  (sort (remove-duplicates (mapcar #'kairos/datom:datom-a datoms)
                            :test #'eq)
        #'string< :key #'symbol-name))

(defun column-name (attribute)
  "The wide-table column name for ATTRIBUTE: the attribute name with
slashes replaced by underscores (BI tools and SQL identifiers prefer
it; the datoms table keeps the full names)."
  (string-downcase (substitute #\_ #\/ (symbol-name attribute))))

(defun latest-values-by-entity (datoms)
  "An eq hash of entity to ((attribute . value) ...) with the LATEST
assertion per (entity, attribute) in DATOMS. Retractions remove the
cell: a retracted attribute is absent from the wide table."
  (let ((table (make-hash-table))
        (latest (make-hash-table :test 'equal)))
    ;; Keyed (e . a): keep the highest-tx assertion; a retraction at
    ;; or after it deletes the entry.
    (dolist (d datoms)
      (let* ((key (cons (kairos/datom:datom-e d) (kairos/datom:datom-a d)))
             (prev (gethash key latest)))
        (cond ((kairos/datom:datom-added-p d)
               (when (or (null prev)
                         (>= (kairos/datom:datom-tx d) (cdr prev)))
                 (setf (gethash key latest)
                       (cons (kairos/datom:datom-v d)
                             (kairos/datom:datom-tx d)))))
              (t (remhash key latest)))))
    (maphash (lambda (key entry)
               (push (cons (cdr key) (car entry))
                     (gethash (car key) table)))
             latest)
    table))

(defun export-datoms-csv (db path)
  "Write the datoms table (entity, attribute, value, tx, added) for
DB to PATH as CSV. Works on any view: an as-of basis writes only the
datoms visible at that transaction; a history view includes
retractions. Returns PATH."
  (with-open-file (stream path :direction :output
                                 :if-exists :supersede
                                 :external-format :utf-8)
    (write-csv-row stream '("entity" "attribute" "value" "tx" "added"))
    (dolist (d (sort (visible-datoms db)
                     #'< :key #'kairos/datom:datom-e))
      (write-csv-row stream (datom-csv-fields d))))
  path)

(defun export-entities-csv (db path)
  "Write the wide entities table for DB to PATH as CSV: one row per
entity, one column per attribute (card-many values joined with
\"; \"). The cell set is the LATEST assertion per (entity,
attribute) among the datoms visible in DB: an as-of basis pivots the
data as it stood then, and retractions leave the cell empty.
Returns PATH."
  (let* ((datoms (visible-datoms db))
         (columns (attribute-order datoms))
         (values (latest-values-by-entity datoms))
         (entities (sort (loop for e being each hash-key of values
                               collect e)
                         #'<)))
    (with-open-file (stream path :direction :output
                                   :if-exists :supersede
                                   :external-format :utf-8)
      (write-csv-row stream (cons "entity"
                                  (mapcar #'column-name columns)))
      (dolist (e entities)
        (write-csv-row
         stream
         (cons e
               (mapcar (lambda (attr)
                         (let ((v (cdr (assoc attr (gethash e values)
                                                :test #'eq))))
                           (csv-field v)))
                       columns)))))
    path))

;; ── The DuckDB hop ──

(defun duckdb-cli-p ()
  "Whether the DuckDB command line tool is on PATH."
  (and (ignore-errors (uiop:run-program '("duckdb" "--version")
                                        :output :string))
       t))

(defun export-duckdb (db duckdb-path &key (csv-directory nil))
  "Materialize DB (a basis or any view) into a DuckDB database file at
DUCKDB-PATH.

Writes the two CSV tables (datoms, entities) into CSV-DIRECTORY (a
temporary directory when NIL), then, when the DuckDB CLI is
available, builds DUCKDB-PATH with both tables from them. Without the
CLI, the CSVs are written beside DUCKDB-PATH and the exact command to
finish the import is returned as the second value, so the export is
never blocked on a missing tool.

Returns PATH and a status: :DUCKDB when the database was built,
:CSV-ONLY with the printed command otherwise."
  (let* ((tmp (or csv-directory
                  (pathname-directory-pathname duckdb-path)))
         (datoms-csv (merge-pathnames "kairos-datoms.csv" tmp))
         (entities-csv (merge-pathnames "kairos-entities.csv" tmp))
         (ensure-dir (ensure-directories-exist tmp))
         (command (format nil
                          "duckdb \"~A\" -c \"CREATE OR REPLACE TABLE datoms AS SELECT * FROM read_csv('~A', header=true); CREATE OR REPLACE TABLE entities AS SELECT * FROM read_csv('~A', header=true);\""
                          duckdb-path datoms-csv entities-csv)))
    (declare (ignore ensure-dir))
    (export-datoms-csv db datoms-csv)
    (export-entities-csv db entities-csv)
    (if (duckdb-cli-p)
        (progn
          (uiop:run-program
           (list "duckdb" (namestring duckdb-path) "-c"
                 (format nil
                         "CREATE OR REPLACE TABLE datoms AS SELECT * FROM read_csv('~A', header=true); CREATE OR REPLACE TABLE entities AS SELECT * FROM read_csv('~A', header=true);"
                         (namestring datoms-csv) (namestring entities-csv)))
           :output :string)
          (values duckdb-path :duckdb))
        (values duckdb-path
                (format nil "~A~%~A"
                        "DuckDB CLI not found; the CSVs are ready. Run:"
                        command)))))
