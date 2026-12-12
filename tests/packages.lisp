;;;; tests/packages.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Test package definitions for Kairos.

(defpackage #:kairos/tests
  (:use #:cl #:fiveam)
  (:export #:run-tests)
  (:documentation
   "Test suite for Kairos.

Run all tests with:
  (kairos/tests:run-tests)

Or via ASDF:
  asdf:test-system :kairos"))

(defpackage #:kairos/tests/datom
  (:use #:cl #:fiveam #:kairos/datom)
  (:documentation "Unit tests for the datom model and encoding."))

(defpackage #:kairos/tests/compact
  (:use #:cl #:fiveam #:kairos/datom #:kairos/compact)
  (:documentation "Unit tests for compact datom representation."))

(defpackage #:kairos/tests/wire
  (:use #:cl #:fiveam
        #:kairos/wire
        #:kairos/crypto
        #:kairos/datom
        #:kairos/transactor
        #:kairos/schema)
  (:documentation "Unit tests for the wire protocol."))

(defpackage #:kairos/tests/backup
  (:use #:cl #:fiveam
        #:kairos/backup
        #:kairos/datom
        #:kairos/transactor
        #:kairos/schema
        #:kairos/storage/block
        #:kairos/storage/wal)
  (:documentation "Unit tests for backup and restore."))

(defpackage #:kairos/tests/migration
  (:use #:cl #:fiveam
        #:kairos/migration
        #:kairos/datom
        #:kairos/transactor
        #:kairos/schema)
  (:documentation "Unit tests for schema migration."))

(defpackage #:kairos/tests/blob
  (:use #:cl #:fiveam
        #:kairos/blob
        #:kairos/datom
        #:kairos/transactor
        #:kairos/schema
        #:kairos/storage/block
        #:kairos/peer)
  (:documentation "Unit tests for blob storage."))

(defpackage #:kairos/tests/schema
  (:use #:cl #:fiveam #:kairos/schema #:kairos/conditions)
  (:documentation "Unit tests for the schema model."))

(defpackage #:kairos/tests/conditions
  (:use #:cl #:fiveam #:kairos/conditions)
  (:documentation "Unit tests for condition types and restarts."))

(defpackage #:kairos/tests/storage
  (:use #:cl #:fiveam
        #:kairos/storage/block
        #:kairos/storage/segment
        #:kairos/storage/wal
        #:kairos/storage/btree
        #:kairos/crypto
        #:kairos/datom)
  (:import-from #:ironclad
                #:ascii-string-to-byte-array)
  (:documentation "Unit tests for the storage layer."))

(defpackage #:kairos/tests/indexes
  (:use #:cl #:fiveam
        #:kairos/index/eavt
        #:kairos/index/aevt
        #:kairos/index/avet
        #:kairos/index/vaet
        #:kairos/datom)
  (:documentation "Unit tests for the index layer."))

(defpackage #:kairos/tests/transactor
  (:use #:cl #:fiveam
        #:kairos/transactor
        #:kairos/datom
        #:kairos/schema
        #:kairos/conditions
        #:kairos/index/eavt
        #:kairos/storage/wal)
  (:documentation "Unit tests for the transactor."))

(defpackage #:kairos/tests/query
  (:use #:cl #:fiveam
        #:kairos/query/parser
        #:kairos/query/compiler
        #:kairos/query/planner
        #:kairos/query/executor
        #:kairos/query/rules
        #:kairos/transactor
        #:kairos/datom
        #:kairos/schema
        #:kairos/conditions)
  (:documentation "Unit tests for the query engine."))

(defpackage #:kairos/tests/api
  (:use #:cl #:fiveam
        #:kairos/api
        #:kairos/cache
        #:kairos/peer
        #:kairos/transactor
        #:kairos/datom
        #:kairos/schema)
  (:shadowing-import-from #:kairos/api
                          #:transact #:db #:db-as-of #:db-since #:db-history
                          #:db-basis #:with-transaction #:q
                          #:tx-assert #:tx-retract)
  (:documentation "Unit tests for the cache, peer, and public API."))

(defpackage #:kairos/tests/e2e
  (:use #:cl #:fiveam
        #:kairos/api
        #:kairos/transactor
        #:kairos/datom
        #:kairos/schema
        #:kairos/query/parser
        #:kairos/query/compiler
        #:kairos/query/executor
        #:kairos/query/rules)
  (:shadowing-import-from #:kairos/api
                          #:transact #:db #:db-as-of #:db-since #:db-history
                          #:db-basis #:with-transaction #:q
                          #:tx-assert #:tx-retract)
  (:documentation "End-to-end integration tests for Kairos."))

(defpackage #:kairos/tests/crypto
  (:use #:cl #:fiveam #:kairos/crypto)
  (:import-from #:ironclad
                #:ascii-string-to-byte-array)
  (:documentation "Unit tests for the crypto module: encryption,
authentication, and authorization."))

(defpackage #:kairos/tests/checkpoint
  (:use #:cl #:fiveam
        #:kairos/checkpoint
        #:kairos/datom
        #:kairos/transactor
        #:kairos/schema
        #:kairos/storage/wal)
  (:documentation "Unit tests for WAL checkpointing and truncation."))

(defpackage #:kairos/tests/paging
  (:use #:cl #:fiveam
        #:kairos/paging
        #:kairos/excision
        #:kairos/transactor
        #:kairos/datom
        #:kairos/schema
        #:kairos/query/executor)
  (:shadowing-import-from #:kairos/transactor
                          #:transact #:db #:db-as-of #:db-since
                          #:db-history #:db-basis #:with-transaction)
  (:documentation "Paged segments, excision, and backend tests."))

(defpackage #:kairos/tests/ops
  (:use #:cl #:fiveam
        #:kairos/wire
        #:kairos/transactor
        #:kairos/datom
        #:kairos/schema
        #:kairos/metrics
        #:kairos/pool)
  (:shadowing-import-from #:kairos/transactor
                          #:transact #:db #:db-as-of #:db-since
                          #:db-history #:db-basis #:with-transaction)
  (:documentation "Tests for Phase 11 P5: pool, result cache, metrics."))

(defpackage #:kairos/tests/export
  (:use #:cl #:fiveam
        #:kairos/export
        #:kairos/transactor
        #:kairos/datom
        #:kairos/schema)
  (:shadowing-import-from #:kairos/transactor
                          #:transact #:db #:db-as-of #:db-since
                          #:db-history #:db-basis #:with-transaction)
  (:documentation "Tests for the DuckDB export bridge."))

(in-package #:kairos/tests)

(defun run-tests ()
  "Run all Kairos test suites and report results."
  (run! :kairos))

(def-suite :kairos
  :description "All Kairos tests.")
