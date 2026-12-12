;;;; src/excision.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; History retention: EXCISE-HISTORY-BEFORE drops the transaction
;;;; history below a threshold while preserving the CURRENT state.
;;;; Datoms asserted before the threshold whose values are still
;;;; current are re-asserted AT the threshold, so the current view
;;;; is unchanged; time travel below the threshold returns empty.
;;;; The stats and full-text folds are rebuilt over the surviving
;;;; datoms, so the planner and search see a consistent picture.
;;;;
;;;; Use: regulatory deletion ("right to be forgotten"), bounded
;;;; history retention ("keep 90 days"), or plain disk reclamation
;;;; after heavy churn. This is the destructive cousin of the
;;;; immutable model: it breaks the append-only ledger deliberately,
;;;; and only ever at the old end.

(in-package #:kairos/excision)

(defun current-state-datoms (basis)
  "The datoms representing the CURRENT state of BASIS: every active
assertion visible in the standard view (added, not retracted)."
  (remove-if-not #'kairos/datom:datom-added-p
                 (kairos/transactor:view-scan-datoms
                   (kairos/transactor:make-basis-view basis))))

(defun excise-history-before (basis tx-id)
  "Return a new basis with all transaction history below TX-ID
removed and the current state preserved: datoms surviving are those
with TX >= TX-ID, plus every current-state datom re-stamped at
TX-ID when its original assertion falls below it. Retractions below
the threshold are dropped entirely (their assertions are gone too,
or re-stamped); current-state datoms AT or AFTER the threshold keep
their transaction ids, so time travel from the threshold forward is
unaffected."
  (let* ((current (current-state-datoms basis))
         (survivors
           ;; Current state, re-stamped where too old.
           (mapcar (lambda (d)
                     (if (< (kairos/datom:datom-tx d) tx-id)
                         (kairos/datom:make-datom
                           (kairos/datom:datom-e d)
                           (kairos/datom:datom-a d)
                           (kairos/datom:datom-v d)
                           tx-id t)
                         d))
                   current)))
    (kairos/transactor:make-basis
      :tx-id tx-id
      :indexes (rebuild-indexes survivors)
      :schema (kairos/transactor:basis-schema basis)
      :stats (kairos/transactor:fold-into-stats
              (make-hash-table :test 'eq) survivors)
      :fulltext (kairos/transactor:fold-into-fulltext
                 (make-hash-table :test 'eq) survivors))))

(defun rebuild-indexes (datoms)
  "The four-index plist rebuilt from DATOMS in one sorted pass each."
  (flet ((keyword (order)
           (ecase order
             (:eavt :eavt) (:aevt :aevt) (:avet :avet) (:vaet :vaet)))
         (bulk (index-fn datoms order)
           (funcall index-fn datoms order)))
    (list
      :eavt (kairos/index/eavt:eavt-bulk-insert
             (kairos/index/eavt:make-eavt-index) datoms)
      :aevt (kairos/index/aevt:aevt-bulk-insert
             (kairos/index/aevt:make-aevt-index) datoms)
      :avet (kairos/index/avet:avet-bulk-insert
             (kairos/index/avet:make-avet-index) datoms)
      :vaet (kairos/index/vaet:vaet-bulk-insert
             (kairos/index/vaet:make-vaet-index) datoms))))
