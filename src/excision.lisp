;;;; src/excision.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Logical retention creates a separate immutable basis, not physical deletion.

(in-package #:kairos/excision)

(defun current-state-datoms (basis)
  "The datoms representing the CURRENT state of BASIS: every active
assertion visible in the standard view (added, not retracted)."
  (remove-if-not #'kairos/datom:datom-added-p
                 (kairos/transactor:view-scan-datoms
                   (kairos/transactor:make-basis-view basis))))

(defun excise-history-before (basis tx-id)
  "Return a new basis preserving every as-of state from TX-ID through
the original head. Does not modify existing snapshots or durable storage."
  (let ((head (kairos/transactor:basis-tx-id basis)))
    (unless (and (integerp tx-id) (<= 0 tx-id head))
      (error "Retention cutoff ~S outside the transaction range 0..~D." tx-id head))
    (let ((cutoff (kairos/transactor:db-as-of basis tx-id))
          (history (kairos/transactor:db-history basis)))
      (kairos/checkpoint:build-basis-from-datoms
       (append
        (loop for d in (kairos/transactor:view-scan-datoms cutoff)
              when (< (kairos/datom:datom-tx d) tx-id)
                collect (kairos/datom:make-datom
                         (kairos/datom:datom-e d) (kairos/datom:datom-a d)
                         (kairos/datom:datom-v d) tx-id))
        (loop for d in (kairos/transactor:view-scan-datoms history)
              when (>= (kairos/datom:datom-tx d) tx-id) collect d))
       (kairos/transactor:basis-schema basis) head
       :times (loop for stamp in (kairos/transactor::basis-times basis)
                    for id downfrom head to (max 1 tx-id) collect stamp)))))
