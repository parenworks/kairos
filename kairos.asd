;;;; kairos.asd
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; ASDF system definition for Kairos, an immutable, time-traveling
;;;; EAV database with a Datalog query engine, written in pure Common
;;;; Lisp.  The system is organised as a tree of sub-systems so that
;;;; consumers can load only the pieces they need (e.g. the query
;;;; engine without the transactor).

(asdf:defsystem #:kairos
  :description "Immutable, time-traveling EAV database with Datalog query engine"
  :author "Glenn"
  :license "AGPL-3.0-or-later"
  :version "0.0.1"
  :depends-on (#:bordeaux-threads
               #:ironclad
               #:cl+ssl
               #:cl-ppcre
               #:iolib
               #:cl-conspack
               #:babel
               #:ieee-floats
               #:cl-fad
               #:sb-posix)
  :in-order-to ((test-op (test-op #:kairos/tests)))
  :components
  ((:module "src"
    :components
    ((:file "packages")
     (:file "conditions"   :depends-on ("packages"))
     (:file "crypto"       :depends-on ("packages" "conditions"))
     (:file "datom"        :depends-on ("packages"))
     (:file "schema"       :depends-on ("datom" "conditions"))
     (:file "cache"        :depends-on ("packages"))
     (:file "compact"      :depends-on ("datom"))
     (:module "storage"
      :depends-on ("datom" "conditions" "crypto")
      :components
      ((:file "block")
       (:file "s3"      :depends-on ("block"))
       (:file "segment" :depends-on ("block"))
       (:file "wal"     :depends-on ("block"))
       (:file "btree"   :depends-on ("segment" "block"))))
     (:module "index"
      :depends-on ("datom" "storage")
      :components
      ((:file "eavt")
       (:file "aevt")
       (:file "avet")
       (:file "vaet")))
     (:file "transactor"   :depends-on ("storage" "index" "schema"))
     (:file "memcached"    :depends-on ("storage"))
     (:file "peer"         :depends-on ("storage" "index" "cache" "transactor" "memcached"))
     (:module "query"
      :depends-on ("datom" "index" "schema" "transactor")
      :components
      ((:file "parser")
       (:file "rules"    :depends-on ("parser"))
       (:file "compiler" :depends-on ("parser" "rules"))
       (:file "planner"  :depends-on ("compiler"))
       (:file "executor" :depends-on ("planner"))))
     (:file "api"          :depends-on ("peer" "query" "transactor" "checkpoint"))
     (:file "wire"         :depends-on ("api" "transactor" "query" "crypto" "metrics"))
     (:file "admin"        :depends-on ("wire" "checkpoint"))
     (:file "backup"       :depends-on ("transactor" "storage" "schema" "checkpoint"))
     (:file "checkpoint"   :depends-on ("transactor" "storage" "index" "schema"))
     (:file "migration"    :depends-on ("transactor" "schema" "datom" "checkpoint"))
     (:file "export"       :depends-on ("transactor" "datom"))
     (:file "metrics"      :depends-on ("packages"))
     (:file "pool"         :depends-on ("wire"))
     (:file "paging"       :depends-on ("transactor" "storage" "datom" "cache"))
     (:file "sharding"     :depends-on ("paging" "checkpoint"))
     (:file "excision"     :depends-on ("transactor" "checkpoint"))
     (:file "blob"         :depends-on ("storage" "transactor" "peer" "schema"))))))

(asdf:defsystem #:kairos/tests
  :description "Test suite for Kairos"
  :depends-on (#:kairos #:fiveam)
  :perform (test-op (o c)
             (uiop:symbol-call :kairos/tests :run-tests))
  :components
  ((:module "tests"
    :components
    ((:file "packages")
     (:file "conditions" :depends-on ("packages"))
     (:file "datom"      :depends-on ("packages"))
     (:file "schema"     :depends-on ("packages"))
     (:file "storage"    :depends-on ("packages"))
     (:file "indexes"    :depends-on ("packages"))
     (:file "transactor" :depends-on ("packages"))
     (:file "query"     :depends-on ("packages"))
     (:file "api"       :depends-on ("packages"))
     (:file "compact"   :depends-on ("packages"))
     (:file "wire"      :depends-on ("packages"))
     (:file "backup"    :depends-on ("packages"))
     (:file "migration" :depends-on ("packages"))
     (:file "export"    :depends-on ("packages"))
     (:file "ops"      :depends-on ("packages"))
     (:file "paging"   :depends-on ("packages"))
     (:file "reliability" :depends-on ("packages"))
     (:file "blob"      :depends-on ("packages"))
     (:file "crypto"    :depends-on ("packages"))
     (:file "checkpoint" :depends-on ("packages"))
     (:file "e2e"       :depends-on ("packages"))))))

(asdf:defsystem #:kairos/tools/api-doc
  :description "API documentation generator for Kairos"
  :depends-on (#:kairos #:sb-introspect)
  :components
  ((:module "tools"
    :components
    ((:file "api-doc")))))
