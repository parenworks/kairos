;;;; SPDX-License-Identifier: AGPL-3.0-or-later
(in-package #:kairos.site)

(defparameter *flight*
  #(("Preflight" 0) ("Ascent" 120) ("Earth orbit" 400)
    ("Transfer" 93000) ("Approach" 370000) ("Lunar orbit" 384300)
    ("Landing" 384400)))

(defun record-phase (number)
  (destructuring-bind (phase distance) (aref *flight* (1- number))
    (kairos:transact
     (list (kairos:make-datom 1 :probe/phase phase)
           (kairos:make-datom 1 :probe/km distance)))))

(defun read-phase (tx)
  (let ((row (kairos:q-first :select (?phase ?km)
                             :where ((1 :probe/phase ?phase)
                                     (1 :probe/km ?km))
                             :in (:as-of tx))))
    (values (cdr (assoc '?phase row)) (cdr (assoc '?km row)))))

(defun begin-flight ()
  (kairos:connect :memory :cache-capacity 8
                  :schema (kairos:defschema
                            (:probe/phase :db.type/string :db.card/one)
                            (:probe/km :db.type/integer :db.card/one)))
  (loop for n from 1 to 5 do (record-phase n)))

(defun flight-db ()
  ;; Fluxion may dispatch the next request on a different thread.
  ;; Bind the Kairos API context to this session for each operation.
  (let ((peer nil) (writer nil) (rules nil) (lock (bt:make-lock "flight")))
    (lambda (operation)
      (bt:with-lock-held (lock)
        (let ((kairos/api:*peer* peer)
              (kairos/api:*transactor* writer)
              (kairos/api:*rule-db* rules))
          (unwind-protect
               (funcall operation)
            (setf peer kairos/api:*peer*
                  writer kairos/api:*transactor*
                  rules kairos/api:*rule-db*)))))))

(defclass mission (fx:component)
  ((database :reader database :initform (flight-db))
   (selected :accessor selected :initform 3)
   (compare-p :accessor compare-p :initform nil))
  (:default-initargs :id "mission"))

(defmethod initialize-instance :after ((self mission) &key)
  (funcall (database self) #'begin-flight))

(defmethod fx:component-unmounted ((self mission) session)
  (declare (ignore session))
  (funcall (database self) #'kairos:disconnect))

(fx:defaction mission :visit (self params)
  (funcall (database self)
    (lambda ()
      (let* ((head (kairos:db-basis))
             (n (fx:action-field params "tx" :type :integer :min 1 :max head)))
        (cond
          (n (setf (selected self) n))
          ((equal "reset" (fx:action-field params "op"))
           (begin-flight)
           (setf (selected self) 3 (compare-p self) nil))
          ((equal "compare" (fx:action-field params "op"))
           (setf (compare-p self) (not (compare-p self))))
          ((and (equal "commit" (fx:action-field params "op"))
                (< head (length *flight*))
                (eql head (fx:action-field params "head" :type :integer)))
           (record-phase (1+ head))
           (setf (selected self) (kairos:db-basis)))))))
  nil)

(defun tx-label (n)
  (format nil "TX ~2,'0D" n))

(defun timeline (tx head)
  (spinneret:with-html-string
    (:div :class "timeline" :role "group" :aria-label "Choose a transaction"
      (loop for n from 1 to head for phase = (read-phase n) do
        (:button :data-on-click "/action/mission/visit" :data-param-tx n
                 :aria-label (format nil "~A: ~A" (tx-label n) phase)
                 :aria-pressed (if (= n tx) "true" "false")
                 :class (if (<= n tx) "reached" "future")
          (:span :class "tx-id" (tx-label n))
          (:span :class "track" (:i))
          (:span :class "phase" phase))))))

(defun query-html (tx)
  (let ((*print-pretty* nil))
    (spinneret:with-html-string
      (:pre (:code
        "(" (:b "kairos:q") " :select (?phase ?km)" (:br)
        "          :where ((1 " (:em ":probe/phase") " ?phase)" (:br)
        "                  (1 " (:em ":probe/km") " ?km))" (:br)
        "          :in (" (:em ":as-of ") (:b (princ-to-string tx)) "))")))))

(defun fact (attr datoms)
  (kairos:datom-v (find attr datoms :key #'kairos:datom-a)))

(defun comparison-html (from to)
  (multiple-value-bind (added removed) (kairos:db-diff (kairos:db) from to)
    (spinneret:with-html-string
      (:dl
        (:dt "Phase")
        (:dd (:del (fact :probe/phase removed)) " → " (:ins (fact :probe/phase added)))
        (:dt "Distance")
        (:dd (:del (format nil "~:D" (fact :probe/km removed))) " → "
             (:ins (format nil "~:D km" (fact :probe/km added))))))))

(defun mission-html (tx compare)
  (let* ((head (kairos:db-basis))
         (from (if (= tx head) (1- tx) tx))
         (finished (= head (length *flight*))))
    (spinneret:with-html-string
      (:div :id "mission"
        (:div :class "tools"
          (:div :class "demo-title"
            (:raw "<svg aria-hidden='true'><use href='#history'/></svg>")
            (:h2 "Time travel")
            (:span :class "live" (:i) "Live demo"))
          (:div :class "commands"
            (:button :class "reset" :data-on-click "/action/mission/visit" :data-param-op "reset"
              (:raw "<svg aria-hidden='true'><use href='#reset'/></svg>") "Reset")
            (:button :class "commit" :disabled finished :data-on-click "/action/mission/visit"
                     :data-param-op "commit" :data-param-head head
              (if finished "Mission complete" (format nil "+ Commit ~A" (tx-label (1+ head)))))))
        (:p :class "hint" "Follow the Asteria probe. Select a transaction to query its past, or commit the next phase.")
        (:raw (timeline tx head))
        (:div :class "panes"
          (:div :class "query"
            (:div :class "pane-head"
              (:span (if compare "Snapshot comparison" "Datalog query"))
              (:button :class "switch" :data-on-click "/action/mission/visit" :data-param-op "compare"
                (if compare "Show query" "Compare snapshots")))
            (if compare
                (:pre (:code "(" (:b "kairos:db-diff") " (kairos:db) "
                             (format nil "~D ~D)" from head)) (:br)
                      (:span :class "comment" ";; Net changes in active facts"))
                (:raw (query-html tx))))
          (:div :class "result" :role "status" :aria-live "polite"
            (:div :class "pane-head"
              (:span (if compare "Changes" "Query result"))
              (:strong (if compare (format nil "~A → ~A" (tx-label from) (tx-label head))
                           (tx-label tx))))
            (if compare
                (:raw (comparison-html from head))
                (multiple-value-bind (phase km) (read-phase tx)
                  (:dl (:dt "Phase") (:dd phase)
                       (:dt "Distance") (:dd (format nil "~:D km" km)))))))))))

(defmethod fx:render ((self mission))
  (funcall (database self)
           (lambda () (mission-html (selected self) (compare-p self)))))
