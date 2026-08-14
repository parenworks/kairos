(require :asdf)
(push #p"./" asdf:*central-registry*)
(asdf:load-system :kairos)

(defparameter *schema* (kairos/schema:make-schema))
(kairos/schema:register-attribute *schema*
  (make-instance 'kairos/schema:attribute :name :name :type :db.type/string :cardinality :one))
(kairos/schema:register-attribute *schema*
  (make-instance 'kairos/schema:attribute :name :age :type :db.type/integer :cardinality :one))
(kairos/schema:register-attribute *schema*
  (make-instance 'kairos/schema:attribute :name :email :type :db.type/string :cardinality :one :unique t))
(kairos/schema:register-attribute *schema*
  (make-instance 'kairos/schema:attribute :name :likes :type :db.type/ref :cardinality :many :indexed t))

(defparameter *tx* (kairos/transactor:make-transactor :schema *schema*))

;; Bulk transact 600 entities
(let ((datoms '()))
  (dotimes (i 600)
    (push (kairos/datom:make-datom i :name (format nil "user-~D" i)) datoms)
    (push (kairos/datom:make-datom i :age (mod i 50)) datoms)
    (push (kairos/datom:make-datom i :email (format nil "user-~D@test.com" i)) datoms)
    (push (kairos/datom:make-datom i :likes (mod (+ i 1) 600)) datoms))
  (kairos/transactor:transact *tx* (nreverse datoms)))

(defparameter *db* (kairos/transactor:transactor-db *tx*))

;; Benchmark query workload
(format t "~&Benchmarking query workload (50 iterations)...~%")
(let ((start (get-internal-real-time)))
  (dotimes (i 50)
    (dotimes (e 600)
      (kairos/transactor:view-lookup-entity *db* e))
    (dotimes (a 4)
      (kairos/transactor:view-lookup-attribute *db* (nth a '(:name :age :email :likes))))
    (kairos/transactor:view-search-eavt *db* 100 :name)
    (kairos/transactor:view-search-eavt *db* 200 :age 20))
  (let ((elapsed (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
    (format t "~&Query: ~,3f seconds (~,3f ms/iter)~%" elapsed (* elapsed 1000 20))))

;; Benchmark write workload
(format t "~&Benchmarking write workload (4000 transactions x 4 datoms)...~%")
(let ((start (get-internal-real-time)))
  (dotimes (i 4000)
    (let ((e (+ 600 i)))
      (kairos/transactor:transact *tx*
        (list (kairos/datom:make-datom e :name (format nil "new-~D" e))
              (kairos/datom:make-datom e :age (mod i 50))
              (kairos/datom:make-datom e :email (format nil "new-~D@test.com" e))
              (kairos/datom:make-datom e :likes (mod (+ e 1) 600))))))
  (let ((elapsed (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
    (format t "~&Write: ~,3f seconds (~,3f ms/tx)~%" elapsed (* elapsed 1000 4000))))
