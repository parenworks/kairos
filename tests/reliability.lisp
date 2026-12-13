;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:kairos/tests/transactor)

(def-suite :kairos/reliability :in :kairos)
(in-suite :kairos/reliability)

(defun project-schema ()
  (kairos:defschema
    (:task/name :db.type/string :db.card/one)
    (:task/priority :db.type/integer :db.card/one)
    (:task/tag :db.type/string :db.card/many)
    (:task/parent :db.type/ref :db.card/one)))

(defun task (id name)
  (make-datom id :task/name name))

(test clocked-snapshots
  (uiop:with-temporary-file (:pathname path :type "log")
    (uiop:with-temporary-file (:pathname backup :type "kdb")
      (let ((checkpoint (kairos/checkpoint:checkpoint-path path))
            (wal (make-wal path))
            (schema (project-schema))
            (stamp nil))
        (assert (not (probe-file checkpoint)))
        (unwind-protect
             (progn
               (wal-append wal (list (task 1 "A")) :timestamp 1000)
               (wal-append wal (list (task 1 "B")) :timestamp 2000)
               (wal-append wal (list (task 2 "C")) :timestamp 2000)
               (wal-close wal)
               (kairos:with-db (path :schema schema)
                 (let* ((db (kairos:db)) (view (kairos:db-at-time db 1999)))
                   (is (= 0 (transaction-at db 999)))
                   (is (= 1 (basis-tx-id view)))
                   (is (= 3 (transaction-at db 2000)))
                   (is (= 1 (transaction-at view 2000)))
                   (is (null (transaction-time view 2)))
                   (is (= 1 (length (view-scan-datoms (db-history view)))))
                   (is (equal '(((?name . "A")))
                              (kairos:q :select (?name) :where ((1 :task/name ?name))
                                        :in (:at-time 1000))))
                   (multiple-value-bind (added removed) (kairos:db-diff db 1 3)
                     (is (equal '("B" "C") (sort (mapcar #'datom-v added) #'string<)))
                     (is (equal '("A") (mapcar #'datom-v removed))))
                   (signals error (db-diff view 0 2)))
                 (kairos/checkpoint:checkpoint-and-truncate kairos/api::*transactor*)
                 (kairos:transact (list (task 1 "A")))
                 (setf stamp (transaction-time (kairos:db) 4))
                 (is (plusp stamp)))
               (kairos:with-db (path)
                 (is (= stamp (transaction-time (kairos:db) 4)))
                 (is (= 3 (transaction-at (kairos:db) (1- stamp))))
                 (multiple-value-bind (added removed) (db-diff (kairos:db) 1 4)
                   (is (equal '("C") (mapcar #'datom-v added)))
                   (is (null removed)))
                 (kairos/backup:backup-to-file kairos/api::*transactor* backup))
               (let ((db (transactor-db (kairos/backup:restore-from-file backup))))
                 (is (= 1000 (transaction-time db 1)))
                 (is (= stamp (transaction-time db 4)))))
          (when (kairos/storage/wal::wal-stream wal) (wal-close wal))
          (uiop:delete-file-if-exists checkpoint))))))

(test unclocked-snapshot-prefix
  (let* ((legacy (make-basis :schema (project-schema) :tx-id 4))
         (db (apply-transaction legacy (list (task 1 "First dated")) 5 2000)))
    (signals error (transaction-at db 1999))
    (is (= 5 (transaction-at db 2000)))
    (is (null (transaction-time db 4)))
    (is (null (transaction-time legacy 5)))))

(test v2-checkpoint-without-times
  (uiop:with-temporary-file (:pathname path :type "log")
    (let* ((file (kairos/checkpoint:checkpoint-path path))
           (magic kairos/checkpoint::+checkpoint-magic+)
           (schema (project-schema))
           (form (list magic 1 (kairos/checkpoint::encode-schema-for-checkpoint schema)
                       (vector (kairos/datom:encode-datom (make-datom 1 :task/name "Old" 1))) nil)))
      (assert (not (probe-file file)))
      (unwind-protect
           (progn
             (with-open-file (out file :direction :output :element-type '(unsigned-byte 8))
               (kairos/checkpoint::write-uint32 out magic)
               (kairos/checkpoint::write-uint32 out 2)
               (write-byte 0 out)
               (write-sequence (kairos/storage/wal::protect-bytes (conspack:encode form) nil) out))
             (kairos:with-db (path)
               (is (equal "Old" (getf (kairos:entity 1) :task/name)))
               (is (null (transaction-time (kairos:db) 1)))
               (signals error (transaction-at (kairos:db) 0)))
             (let ((wal (make-wal path)))
               (unwind-protect (wal-append wal (list (task 1 "Old")) :timestamp 1234)
                 (wal-close wal)))
             (kairos:with-db (path)
               (is (= 1234 (transaction-time (kairos:db) 1)))))
        (uiop:delete-file-if-exists file)))))

(test writer-ownership-and-schema-identity
  (uiop:with-temporary-file (:pathname path :type "log")
    (let ((checkpoint (kairos/checkpoint:checkpoint-path path))
          (wrong (kairos:defschema (:task/name :db.type/string :db.card/many))))
      (assert (not (probe-file checkpoint)))
      (unwind-protect
           (progn
             (kairos:with-db (path :schema (project-schema))
               (kairos:transact (list (task 1 "Original")))
               (signals writer-busy (make-wal path)))
             (signals error (kairos:with-db (path :schema wrong) (kairos:db)))
             (kairos:with-db (path :schema (project-schema))
               (kairos/checkpoint:checkpoint-and-truncate kairos/api::*transactor*)
               (signals writer-busy (make-wal path)))
             (signals error (kairos:with-db (path :schema wrong) (kairos:db)))
             (kairos:with-db (path)
               (is (equal "Original" (getf (kairos:entity 1) :task/name)))))
        (uiop:delete-file-if-exists checkpoint)))))

(test damaged-wal-is-not-a-torn-tail
  (uiop:with-temporary-file (:pathname path)
    (let ((wal (make-wal path)))
      (unwind-protect (wal-append wal (list (task 1 "Original"))) (wal-close wal)))
    (with-open-file (out path :direction :io :if-exists :overwrite :element-type '(unsigned-byte 8))
      (file-position out (- (file-length out) 10))
      (write-byte 0 out))
    (signals error (make-wal path))))

(test repair-preserves-original
  (uiop:with-temporary-file (:pathname path)
    (uiop:with-temporary-file (:pathname copy)
      (let ((wal (make-wal path)))
        (unwind-protect (wal-append wal (list (task 1 "Saved"))) (wal-close wal)))
      (with-open-file (out path :direction :output :if-exists :append :element-type '(unsigned-byte 8))
        (write-byte 1 out))
      (signals error (copy-wal-prefix path copy))
      (delete-file copy)
      (let ((original (kairos/backup::read-file-bytes path)))
        (is (= 1 (copy-wal-prefix path copy)))
        (is (equalp original (kairos/backup::read-file-bytes path))))
      (let ((wal (make-wal copy)))
        (unwind-protect
             (is (= 2 (tx-record-id (wal-append wal (list (task 2 "Next"))))))
          (wal-close wal))))))

(defclass failing-wal (wal)
  ((observer :accessor observer)))

(defmethod wal-sync ((wal failing-wal))
  (funcall (observer wal))
  (error "Simulated sync failure"))

(test failed-sync-is-not-a-commit
  (uiop:with-temporary-file (:pathname path)
    (let* ((wal (change-class (make-wal path) 'failing-wal))
           (tx (make-transactor :wal wal :schema (project-schema)))
           (seen nil)
           (reports nil))
      (unwind-protect
           (progn
             (setf (observer wal) (lambda () (setf seen (db-basis tx))))
             (add-tx-listener tx (lambda (&rest report) (push report reports)))
             (signals error (transact tx (list (task 1 "Unconfirmed"))))
             (is (eql 0 seen))
             (is (= 0 (db-basis tx)))
             (is (null reports))
             (signals error (transact tx (list (task 2 "Must reopen")))))
        (wal-close wal)))))

(test public-reopen-and-tempids
  (uiop:with-temporary-file (:pathname path :type "log")
    (let ((schema (project-schema)))
      (kairos:with-db (path :schema schema)
        (multiple-value-bind (view ids)
            (kairos:transact (list (task "first" "Alpha") (task 1 "Existing")))
          (is (equal '(("first" . 2)) ids))
          (is (= 1 (basis-tx-id view)))))
      (signals error (kairos:with-db (path) (kairos:db)))
      (kairos:with-db (path :schema schema)
        (is (= 1 (kairos:db-basis)))
        (is (equal "Existing" (getf (kairos:entity 1) :task/name)))
        (is (equal "Alpha" (getf (kairos:entity 2) :task/name)))
        (is (equal '(("next" . 3))
                   (nth-value 1 (kairos:transact (list (task "next" "Beta"))))))))))

(test rotated-wal-requires-its-checkpoint
  (uiop:with-temporary-file (:pathname path :type "log")
    (let* ((checkpoint (kairos/checkpoint:checkpoint-path path))
           (wal (make-wal path))
           (tx (make-transactor :schema (project-schema) :wal wal)))
      (assert (not (probe-file checkpoint)))
      (unwind-protect
           (progn
             (transact tx (list (task 1 "Original")))
             (signals error (kairos/checkpoint:truncate-wal wal 1))
             (is (= 1 (length (wal-read wal))))
             (kairos/checkpoint:checkpoint-and-truncate tx)
             (wal-close wal)
             (signals error (make-transactor :schema (project-schema) :wal (make-wal path)))
             (delete-file checkpoint)
             (signals error (kairos/checkpoint:make-transactor-with-checkpoint
                             path :schema (project-schema))))
        (wal-close wal)
        (uiop:delete-file-if-exists checkpoint)))))

(test checkpoint-empty-wal-two-restarts
  (uiop:with-temporary-file (:pathname path :type "log")
    (let ((checkpoint (kairos/checkpoint:checkpoint-path path)))
      (assert (not (probe-file checkpoint)))
      (flet ((open-db ()
               (kairos/checkpoint:make-transactor-with-checkpoint
                path :schema (project-schema))))
        (unwind-protect
             (let ((tx (open-db)))
               (unwind-protect
                    (progn
                      (transact tx (list (task 1 "Alpha") (task 10 "Other")))
                      (transact tx (list (task 1 "Beta")))
                      (kairos/checkpoint:checkpoint-and-truncate tx)
                      (wal-close (transactor-wal tx))
                      (setf tx (open-db))
                      (is (equal '(1) (fulltext-search (transactor-db tx) "beta")))
                      (is (equal '(1) (fulltext-search (db-as-of (transactor-db tx) 1) "alpha")))
                      (is (eql 2 (getf (gethash :task/name (basis-stats (transactor-full-db tx)))
                                       :count)))
                      (multiple-value-bind (view ids) (transact tx (list (task "new" "Gamma")))
                        (is (= 3 (basis-tx-id view)))
                        (is (equal '(("new" . 11)) ids)))
                      (wal-close (transactor-wal tx))
                      (setf tx (open-db))
                      (is (= 3 (db-basis tx)))
                      (is (equal '(11) (fulltext-search (transactor-db tx) "gamma"))))
                 (wal-close (transactor-wal tx))))
          (uiop:delete-file-if-exists checkpoint))))))

(test interrupted-checkpoint-preserves-last-good-file
  (uiop:with-temporary-file (:pathname path :type "ckpt")
    (let ((tx (make-transactor :schema (project-schema))))
      (transact tx (list (task 1 "First")))
      (kairos/checkpoint:create-checkpoint tx :path path)
      (signals error
        (kairos/checkpoint::with-durable-replacement (out path)
          (write-byte 0 out)
          (error "Interrupted during checkpoint write")))
      (let ((saved (kairos/checkpoint:load-checkpoint path)))
        (is (= 1 (kairos/checkpoint:checkpoint-tx-id saved)))
        (is (equal "First" (datom-v (aref (kairos/checkpoint:checkpoint-datoms saved) 0))))))))

(test encrypted-backup-after-rotation
  (uiop:with-temporary-file (:pathname path :type "log")
    (uiop:with-temporary-file (:pathname backup :type "kdb")
      (let* ((checkpoint (kairos/checkpoint:checkpoint-path path))
             (key (kairos/crypto:derive-keys (kairos/crypto:generate-master-secret)))
             (tx (make-transactor :schema (project-schema) :wal (make-wal path :encryption-key key))))
        (assert (not (probe-file checkpoint)))
        (unwind-protect
             (progn
               (transact tx (list (task 1 "Original")))
               (kairos/checkpoint:checkpoint-and-truncate tx)
               (transact tx (list (task 1 "Later") (task 12 "Second")))
               (kairos/backup:backup-to-file tx backup)
               (dolist (file (list checkpoint backup))
                 (is (null (search (babel:string-to-octets "Original")
                                   (kairos/backup::read-file-bytes file)))))
               (signals error (kairos/checkpoint:load-checkpoint checkpoint))
               (signals error (kairos/backup:restore-from-file backup))
               (uiop:with-temporary-file (:pathname dest :type "log")
                 (let ((target (kairos/checkpoint:checkpoint-path dest)))
                   (assert (not (probe-file target)))
                   (unwind-protect
                        (let ((restored (kairos/backup:restore-from-file
                                         backup :wal-path dest :encryption-key key)))
                          (unwind-protect
                               (progn
                                 (is (= 2 (db-basis restored)))
                                 (is (equal '(1) (fulltext-search (db-as-of (transactor-db restored) 1)
                                                                  "original")))
                                 (is (equal '(("next" . 13))
                                            (nth-value 1 (transact restored (list (task "next" "New")))))))
                            (wal-close (transactor-wal restored)))
                          (signals error (kairos/backup:restore-from-file
                                          backup :wal-path dest :encryption-key key))
                          (kairos:with-db (dest :encryption-key key)
                            (is (= 3 (kairos:db-basis)))
                            (is (equal "New" (getf (kairos:entity 13) :task/name)))))
                     (uiop:delete-file-if-exists target)))))
          (wal-close (transactor-wal tx))
          (uiop:delete-file-if-exists checkpoint))))))

(test rotation-and-writes-recover-together
  (uiop:with-temporary-file (:pathname path :type "log")
    (uiop:with-temporary-file (:pathname copy :type "snapshot")
      (let* ((checkpoint (kairos/checkpoint:checkpoint-path path))
             (high (1+ most-positive-fixnum))
             (tx (make-transactor :schema (project-schema) :wal (make-wal path))))
        (assert (not (probe-file checkpoint)))
        (unwind-protect
             (progn
               (transact tx (list (task high "Large")))
               (kairos/checkpoint:checkpoint-and-truncate tx :path copy)
               (wal-close (transactor-wal tx))
               (setf tx (kairos/checkpoint:make-transactor-with-checkpoint path))
               (is (equal (list high) (fulltext-search (transactor-db tx) "large")))
               (let ((writer (bt:make-thread
                              (lambda ()
                                (loop for id from 1 to 40 do
                                  (transact tx (list (task id "Saved"))))))))
                 (unwind-protect
                      (loop repeat 4 do (kairos/checkpoint:checkpoint-and-truncate tx))
                   (bt:join-thread writer)))
               (wal-close (transactor-wal tx))
               (setf tx (kairos/checkpoint:make-transactor-with-checkpoint path))
               (is (= 41 (db-basis tx)))
               (is (= 40 (length (fulltext-search (transactor-db tx) "saved"))))
               (is (equal (list (cons "next" (1+ high)))
                          (nth-value 1 (transact tx (list (task "next" "Later")))))))
          (wal-close (transactor-wal tx))
          (uiop:delete-file-if-exists checkpoint))))))

(test historical-search-and-statistics
  (let* ((tx (make-transactor :schema (project-schema)))
         (old (transact tx (list (task 1 "Alpha") (task 2 "Other")))))
    (transact tx (list (task 1 "Beta")))
    (transact tx (list (task 1 "Gamma")))
    (is (equal '(1) (fulltext-search old "alpha")))
    (is (equal '(1) (fulltext-search (db-as-of (transactor-db tx) 1) "alpha")))
    (is (null (fulltext-search (transactor-db tx) "alpha")))
    (is (= 2 (getf (gethash :task/name (basis-stats (transactor-full-db tx))) :count)))))

(test pull-cardinality-is-schema-driven
  (let* ((tx (make-transactor :schema (project-schema)))
         (one (transact tx (list (make-datom 1 :task/tag "alpha"))))
         (two (transact tx (list (make-datom 1 :task/tag "beta")))))
    (dolist (pattern '(:* (:task/tag)))
      (is (equal '(:task/tag ("alpha")) (view-pull one 1 pattern)))
      (is (equal '(:task/tag ("alpha" "beta")) (view-pull two 1 pattern))))))

(test ordered-reentrant-listeners
  (dolist (group '(t nil))
    (let ((tx (make-transactor :schema (project-schema) :group-commit group))
          (reports nil))
      (add-tx-listener tx (lambda (id datoms view)
                            (declare (ignore datoms view))
                            (when (= id 1) (transact tx (list (task 2 "Child"))))
                            (push id reports)))
      (let ((first (sb-ext:with-timeout 5 (transact tx (list (task 1 "Parent"))))))
        (is (= 1 (basis-tx-id first)))
        (is (= 2 (db-basis tx)))
        (is (equal '(2 1) reports))))))

(test optimized-and-unoptimized-ranges-agree
  (let* ((tx (make-transactor :schema (project-schema)))
         (view (transact tx (loop for n from 21 to 25
                                  collect (make-datom n :task/priority n)))))
    (dolist (predicates '(((<= 23 ?v)) ((> 23 ?v)) ((< 23 ?v)) ((>= 23 ?v))
                          ((>= ?v 22) (<= ?v 24)) ((<= ?v 24) (>= ?v 22))
                          ((>= ?v 24) (<= ?v 22)) ((= ?v 24) (< ?v 24))
                          ((< 21 ?v) (<= ?v 23) (>= ?v 23))))
      (let* ((query `(q :select (?v) :where ((?e :task/priority ?v) ,@predicates)))
             (plain (kairos/query/compiler:compile-query (kairos/query/parser:parse-query query))))
        (is (equal (kairos/query/executor:execute-plan plain :db view)
                   (kairos/query/executor:execute-query query :db view)))))
    (let ((plan (kairos/query/executor:explain-query
                 '(q :select (?v) :where ((?e :task/priority ?v) (>= ?v 23))) :db view)))
      (is (= 4 (length (kairos/query/executor:execute-plan
                        plan :db (transact tx (list (make-datom 9 :task/priority 99))))))))))

(test retention-preserves-the-entire-retained-window
  (let ((tx (make-transactor :schema (project-schema))))
    (transact tx (list (task 1 "Alpha") (task 2 "Original")))
    (transact tx (list (task 2 "Other")))
    (transact tx (list (task 1 "Beta")))
    (transact tx (list (task 1 "Gamma") (make-datom 2 :task/name "Other" 0 nil)))
    (let* ((base (transactor-full-db tx))
           (trimmed (kairos/excision:excise-history-before base 2)))
      (is (= 4 (basis-tx-id trimmed)))
      (is (null (view-scan-datoms (db-as-of trimmed 1))))
      (loop for id from 2 to 4 do
        (is (equal (mapcar #'datom-v (view-scan-datoms (db-as-of base id)))
                   (mapcar #'datom-v (view-scan-datoms (db-as-of trimmed id))))))
      (is (equal '(1) (fulltext-search (db-as-of trimmed 3) "beta")))
      (is (equal '(2) (mapcar #'datom-e (view-lookup-value (db-as-of trimmed 2)
                                                            :task/name "Other"))))
      (signals error (kairos/excision:excise-history-before base 5)))))
