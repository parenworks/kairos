;;;; src/packages.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Package definitions for Kairos.  The public API lives in the
;;;; KAIROS package, which re-exports symbols from the internal
;;;; sub-packages.  Each sub-package owns one architectural layer so
;;;; that the system can be understood and tested layer by layer.

(defpackage #:kairos/conditions
  (:use #:cl)
  (:export #:kairos-error
           #:kairos-storage-error
           #:kairos-transaction-error
           #:kairos-query-error
           #:kairos-schema-error
           #:transaction-conflict
           #:transaction-aborted
           #:unknown-attribute
           #:type-mismatch
           #:query-parse-error
           #:query-compile-error
           #:query-unbound-variable
           #:block-not-found
           #:segment-corrupted
           #:wal-corrupted
           #:signal-transaction-conflict
           #:signal-unknown-attribute
           #:signal-type-mismatch
           ;; Reader functions
           #:storage-error-store
           #:block-not-found-id
           #:segment-corrupted-id
           #:segment-corrupted-reason
           #:wal-corrupted-position
           #:wal-corrupted-reason
           #:transaction-error-tx-id
           #:transaction-conflict-conflicting-tx
           #:transaction-aborted-reason
           #:schema-error-attribute
           #:type-mismatch-value
           #:type-mismatch-expected-type
           #:query-parse-error-form
           #:query-parse-error-reason
           #:query-compile-error-query
           #:query-compile-error-reason
           #:query-unbound-variable-name)
  (:documentation
   "Condition types and restarts for Kairos.

Every error condition in Kairos is a subclass of KAIROS-ERROR so that
application code can establish a single handler for the entire
database.  Sub-types carry context useful for programmatic recovery,
and several expose restarts (e.g. RETRY-TRANSACTION for
TRANSACTION-CONFLICT) so that interactive development and automated
retry share the same code path."))

(defpackage #:kairos/crypto
  (:use #:cl)
  (:import-from #:kairos/conditions #:kairos-error)
  (:export #:encryption-key
           #:encryption-aes-key
           #:encryption-hmac-key
           #:auth-token
           #:auth-provider
           #:crypto-error
           #:decryption-failed
           #:decryption-failed-reason
           #:derive-keys
           #:make-encryption-key-from-file
           #:make-encryption-key-from-env
           #:encrypt
           #:decrypt
           #:generate-master-secret
           #:generate-nonce
           #:nonce-to-iv
           #:constant-time-equal
           #:auth-token-id
           #:auth-token-secret
           #:auth-token-role
           #:authenticate
           #:add-token
           #:remove-token
           #:token-role
           #:role-allows-p
           #:+crypto-version+
           #:+crypto-overhead+
           #:+nonce-size+
           #:+hmac-tag-size+)
  (:documentation
   "Cryptographic primitives for Kairos.

Provides authenticated encryption (AES-256-CTR + HMAC-SHA256) for
encryption at rest, and token-based authentication with role-based
authorization for the wire protocol.

Encryption format: [version:1][nonce:12][ciphertext:N][hmac:32]
The HMAC covers version + nonce + ciphertext (encrypt-then-MAC),
providing confidentiality and integrity."))

(defpackage #:kairos/datom
  (:use #:cl)
  (:export #:datom
           #:make-datom
           #:datom-e
           #:datom-a
           #:datom-v
           #:datom-tx
           #:datom-added-p
           #:datom=
           #:datom-key
           #:encode-datom
           #:decode-datom
           #:*datom-comparators*
           #:eavt-key
           #:aevt-key
           #:avet-key
           #:vaet-key
           #:attribute-id
           #:attribute-name-for-id
           #:register-attribute-id
           #:attr-id-or-self
           #:*attribute-ids*
           #:*id-attributes*)
  (:documentation
   "The EAV tuple model.

A DATOM is the atomic unit of data in Kairos.  It is a 5-tuple of
(entity attribute value transaction-id added-p) where ENTITY and
TRANSACTION-ID are unsigned 64-bit integers, ATTRIBUTE is a symbol
naming a schema attribute, VALUE is a typed scalar or reference, and
ADDED-P is a boolean distinguishing assertions from retractions.

Datoms are compared and sorted by one of four index keys (EAVT, AEVT,
AVET, VAET) so that the same datom can serve all four covering indexes
without reification.  ENCODE-DATOM and DECODE-DATOM convert between
the in-memory struct and a compact octet vector for storage."))

(defpackage #:kairos/schema
  (:use #:cl)
  (:export #:attribute
           #:attribute-name
           #:attribute-type
           #:attribute-cardinality
           #:attribute-unique
           #:attribute-indexed
           #:attribute-history
           #:attribute-doc
           #:schema
           #:make-schema
           #:schema-attributes
           #:schema-fingerprint
           #:schema-attribute
           #:register-attribute
           #:unregister-attribute
           #:attribute-p
           #:value-conforms-p
           #:coerce-value
           #:*type-db*
           #:*cardinality-db*
           #:+type-string+
           #:+type-integer+
           #:+type-float+
           #:+type-instant+
           #:+type-uuid+
           #:+type-ref+
           #:+type-boolean+
           #:+type-bytes+
           #:+card-one+
           #:+card-many+
           #:encode-attribute
           #:decode-attribute
           #:encode-schema
           #:decode-schema)
  (:documentation
   "Schema model for Kairos attributes.

The schema is itself data: each attribute is a CLOS metaobject
describing its value type, cardinality, uniqueness, indexing, and
whether history is retained.  Schemas are mutable within a transactor
session but immutable once committed - a committed schema becomes part
of the database's history and can be queried as-of any transaction.

Attribute types are keyword constants (+TYPE-STRING+, +TYPE-REF+,
etc.) rather than CL types so that the encoding layer can dispatch on
them without introspecting the Lisp type system.  VALUE-CONFORMS-P
validates a Lisp value against an attribute's type and cardinality;
COERCE-VALUE performs lossless conversion where possible."))

(defpackage #:kairos/compact
  (:use #:cl #:kairos/datom)
  (:export #:pack-datom
           #:unpack-datom
           #:make-datom-array
           #:datom-array-push
           #:datom-array-length
           #:datom-array-get
           #:datom-array-sort
           #:datom-array-to-packed
           #:datom-array-from-packed
           #:pack-datom-batch
           #:unpack-datom-batch)
  (:documentation
   "Compact datom representation for reduced GC pressure.

Datoms are the atomic unit of data and are allocated in large numbers.
This module provides batch-oriented datom storage using packed byte
vectors (via ENCODE-DATOM) and typed arrays, reducing per-datom object
overhead for bulk operations like segment building and WAL replay."))

(defpackage #:kairos/wire
  (:use #:cl #:iolib)
  (:import-from #:kairos/crypto
                #:auth-provider
                #:authenticate
                #:auth-token-role
                #:role-allows-p)
  (:export #:*default-port*
           #:*default-host*
           #:wire-server
           #:make-wire-server
           #:start-server
           #:stop-server
           #:accept-and-handle
           #:wire-server-running-p
           #:wire-server-metrics
           #:write-admin-report
           #:wire-server-result-cache
           #:wire-server-result-cache-capacity
           #:wire-server-tls
           #:wire-server-auth-provider
           #:wire-client
           #:make-wire-client
           #:client-connect
           #:client-disconnect
           #:client-connected-p
           #:client-send
           #:client-ping
           #:client-transact
           #:client-query
           #:client-sync
           #:client-entity
           #:client-db-as-of
           #:client-db-since)
  (:documentation
   "Wire protocol for remote peers using iolib and cl-conspack.

The wire protocol allows peers to connect to a remote transactor over
TCP.  Messages are length-prefixed cl-conspack encoded plists.

Operations: :auth, :ping, :transact, :query, :sync, :db-as-of,
:db-since, :entity, :schema.

Security: When :tls is configured, connections are encrypted with
cl+ssl.  When :auth-provider is set, clients must authenticate before
performing any operation.  Authorization is role-based (:admin,
:read-write, :read-only)."))

(defpackage #:kairos/metrics
  (:use #:cl)
  (:export #:metrics
           #:make-metrics
           #:record-query
           #:record-cache-hit
           #:record-cache-miss
           #:record-transact
           #:record-connection
           #:metrics-snapshot
           #:metrics-slow-queries
           #:metrics-query-count
           #:metrics-cache-hit-count
           #:metrics-cache-miss-count
           #:metrics-transact-count
           #:now-seconds)
  (:documentation
   "Operational metrics: counters, a slow-query log, and consistent
snapshots. Cheap by design: lock-protected fixnum bumps plus a
bounded ring of recent slow queries with durations, forms, and
timestamps."))

(defpackage #:kairos/paging
  (:use #:cl)
  (:export #:lazy-btree
           #:make-lazy-btree
           #:lazy-btree-block-id
           #:serialize-btree
           #:deserialize-btree
           #:basis-evict
           #:basis-shard
           #:basis-loaded-p)
  (:documentation
   "Immutable snapshot pages with lazy roots and a bounded child-page cache."))

(defpackage #:kairos/excision
  (:use #:cl)
  (:export #:excise-history-before
           #:current-state-datoms)
  (:documentation
   "History retention: EXCISE-HISTORY-BEFORE drops the transaction
history below a threshold, re-stamping still-current datoms at the
threshold so the current state is preserved while time travel below
it returns empty."))

(defpackage #:kairos/pool
  (:use #:cl)
  (:export #:pool
           #:make-pool
           #:pool-exhausted
           #:close-pool
           #:borrow-connection
           #:return-connection
           #:with-pooled
           #:pool-idle)
  (:documentation
   "A bounded connection pool over a factory function: create on
demand, reuse returned connections, close dead ones. Callers beyond
capacity receive POOL-EXHAUSTED instead of waiting."))

(defpackage #:kairos/export
  (:use #:cl)
  (:export #:export-datoms-csv
           #:export-entities-csv
           #:export-duckdb
           #:duckdb-cli-p)
  (:documentation
   "The DuckDB export bridge: materialize a basis, or any view of it
(as-of, since, history), into CSV files and, when the DuckDB CLI is
available, into a DuckDB database file for BI tools. EXPORT-DUCKDB
never blocks on a missing CLI: it writes the CSVs and returns the
exact command to finish the import."))

(defpackage #:kairos/backup
  (:use #:cl)
  (:export #:backup-to-file
           #:restore-from-file
           #:+backup-magic+
           #:+backup-version+)
  (:documentation
   "Backup and restore utilities for Kairos databases.

The backup format captures the schema, committed history and optional
content-addressed blocks. Restore rebuilds the indexes and optionally
creates a durable checkpoint with a new WAL."))

(defpackage #:kairos/checkpoint
  (:use #:cl)
  (:export #:checkpoint
           #:checkpoint-p
           #:checkpoint-tx-id
           #:checkpoint-datoms
           #:checkpoint-schema
           #:checkpoint-path
           #:load-checkpoint
           #:checkpoint-exists-p
           #:create-checkpoint
           #:truncate-wal
           #:checkpoint-and-truncate
           #:recover-from-checkpoint
           #:build-basis-from-datoms
           #:make-transactor-with-checkpoint
           #:maybe-rotate-wal
           #:wal-size
           #:*default-checkpoint-suffix*
           #:*default-max-wal-size*)
  (:documentation
   "WAL compaction via checkpointing.

A checkpoint serializes the current database basis (all datoms from all
four indexes plus the schema) to a file.  After a checkpoint, WAL records
with tx-id <= the checkpoint's tx-id can be truncated, because the basis
already contains their effects.

On startup, the transactor loads the latest checkpoint (if any) and then
replays only WAL records with tx-id > checkpoint-tx-id.  This keeps
startup time bounded regardless of how many transactions have been
committed over the database's lifetime.

WAL rotation triggers an automatic checkpoint+truncate when the WAL file
exceeds *DEFAULT-MAX-WAL-SIZE* bytes."))

(defpackage #:kairos/migration
  (:use #:cl)
  (:export #:migration
           #:make-migration
           #:migration-name
           #:migration-description
           #:make-add-attribute-migration
           #:make-remove-attribute-migration
           #:make-rename-attribute-migration
           #:make-backfill-migration
           #:apply-migration
           #:apply-migrations
           #:migration-applied-p
           #:applied-migrations)
  (:documentation
   "Schema migration tooling for Kairos.

Migrations allow evolving the database schema over time: adding,
removing, renaming attributes, and backfilling data."))

(defpackage #:kairos/blob
  (:use #:cl)
  (:export #:blob-ref
           #:blob-ref-block-id
           #:blob-ref-size
           #:blob-ref-mime-type
           #:blob-ref-hex
           #:store-blob
           #:retrieve-blob
           #:retrieve-blob-verified
           #:retrieve-blob-via-peer
           #:blob-ref-from-hex
           #:blob-exists-p
           #:delete-blob
           #:store-blob-and-transact
           #:make-blob-attribute
           #:+blob-hash-type+)
  (:documentation
   "Binary large object (blob) storage via content-addressed blocks.

Provides a pattern for storing binary files (images, audio, video) in
Kairos: blobs are stored in the block store (content-addressed by
SHA-256), and their hex hash is stored as a datom value.  This keeps
large binary data out of the in-memory indexes while maintaining
referential integrity and on-demand retrieval through the peer cache."))

(defpackage #:kairos/cache
  (:use #:cl)
  (:export #:cache
           #:make-cache
           #:cache-get
           #:cache-put
           #:cache-evict
           #:cache-clear
           #:cache-size
           #:cache-capacity
           #:cache-hit-p
           #:cache-stats
           #:reset-cache-stats)
  (:documentation
   "LRU cache for index segments and blocks.

The peer caches frequently accessed segments in an in-process LRU to
avoid round-trips to the storage layer.  CACHE-GET returns a cached
segment or NIL; CACHE-PUT inserts a segment, evicting the least
recently used entry when capacity is exceeded.  Hit/miss statistics
are tracked so that cache sizing can be tuned empirically."))

(defpackage #:kairos/storage/block
  (:use #:cl)
  (:import-from #:kairos/crypto
                #:encryption-key
                #:encrypt
                #:decrypt)
  (:export #:block-store
           #:block-id
           #:block-data
           #:make-block-id
           #:make-block-id%
           #:block-id-hash
           #:block-id-string
           #:block-id=
           #:verify-block
           #:block-corruption
           #:block-store-get-verified
           #:block-store-get
           #:block-store-put
           #:block-store-put-with-id
           #:block-store-exists-p
           #:block-store-delete
           #:block-store-list
           #:file-block-store
           #:make-file-block-store
           #:s3-block-store
           #:make-s3-block-store
           #:memory-block-store
           #:make-memory-block-store
           #:encrypted-block-store
           #:make-encrypted-block-store
           #:*default-block-size*)
  (:documentation
   "Content-addressed block store.

A BLOCK-STORE is a mapping from BLOCK-ID (a SHA-256 hash of the
content) to an opaque octet vector.  Blocks are immutable: once
written, their content never changes, which is the foundation of
Kairos's time-travel semantics.

Two implementations are provided:
  - FILE-BLOCK-STORE: persists blocks to a directory on disk, one
    file per block, addressed by hex hash.  Suitable for local
    development and single-peer deployments.
  - MEMORY-BLOCK-STORE: keeps blocks in a hash table.  Suitable for
    testing and ephemeral databases.

Additional backends (S3, DynamoDB) can be implemented by subclassing
BLOCK-STORE and implementing the four generic functions."))

(defpackage #:kairos/storage/segment
  (:use #:cl)
  (:export #:segment
           #:make-segment
           #:segment-id
           #:segment-datoms
           #:segment-count
           #:segment-min-key
           #:segment-max-key
           #:segment-key-order
           #:segment-encode
           #:segment-decode
           #:segment-search
           #:segment-merge
           #:segment-split
           #:segment-empty-p
           #:*segment-threshold*)
  (:documentation
   "Immutable index segments.

A SEGMENT is a sorted, immutable vector of datoms plus metadata
(min/max key, count, key-order function).  Segments are the unit of
index storage: each is content-addressed and stored as a single block
in the block store.

Segments are never modified in place.  When a segment grows beyond
*SEGMENT-THRESHOLD* datoms it is split into two; when adjacent segments
shrink below a watermark they are merged.  Both operations produce new
segment IDs, leaving the originals intact for historical queries."))

(defpackage #:kairos/storage/wal
  (:use #:cl)
  (:import-from #:kairos/crypto
                #:encryption-key
                #:encrypt
                #:decrypt
                #:decryption-failed)
  (:export #:wal
           #:make-wal
           #:wal-append
           #:wal-read
           #:wal-read-from
           #:wal-sync
           #:wal-close
           #:wal-incomplete-p
           #:copy-wal-prefix
           #:writer-busy
           #:check-record-schema
           #:wal-position
           #:wal-path
           #:wal-encryption-key
           #:tx-record
           #:tx-record-id
           #:tx-record-datoms
           #:tx-record-timestamp)
  (:documentation
   "Write-ahead log for transaction durability.

The WAL is the durability primitive of the transactor.  Every
transaction is appended to the WAL and fsync'd before being published
to readers, so that a crash at any point leaves a recoverable log of
all committed transactions.

WAL-APPEND writes a TX-RECORD and returns its monotonically
increasing ID.  WAL-READ-FROM streams records from a given position,
allowing recovery and peer catch-up.  WAL-SYNC forces the operating
system to flush pending writes to disk."))

(defpackage #:kairos/storage/btree
  (:use #:cl)
  (:export #:btree
           #:make-btree
           #:btree-insert
           #:btree-bulk-insert
           #:btree-lookup
           #:btree-range
           #:btree-delete
           #:btree-root
           #:btree-key-order
           #:key-less-p
           #:btree-empty-p
           #:btree-node
           #:resolve-node
           #:load-node
           #:node-keys
           #:btree-node-leaf-p
           #:make-leaf-node
           #:make-internal-node
           #:btree-node-keys
           #:btree-node-children
           #:node-children
           #:node-leaf-p
           #:persistent-btree
           #:make-pbtree
           #:pbtree-insert
           #:pbtree-lookup
           #:pbtree-range
           #:pbtree-snapshot)
  (:documentation
   "Persistent (immutable) B-trees over segments.

The persistent B-tree is the index structure that organizes segments
into a searchable tree.  Each insert produces a new root, leaving the
previous tree intact - this is what enables as-of queries without
copying data.

PBTREE-INSERT returns a new BTREE sharing structure with the old one
where possible.  PBTREE-LOOKUP and PBTREE-RANGE perform point and
range searches respectively.  PBTREE-SNAPSHOT returns the current
root for later as-of querying."))

(defpackage #:kairos/index/eavt
  (:use #:cl)
  (:export #:eavt-index
           #:eavt-tree
           #:make-eavt-index
           #:eavt-search
           #:eavt-range
           #:eavt-insert
           #:eavt-bulk-insert
           #:eavt-remove
           #:eavt-empty-p
           #:eavt-lookup-entity)
  (:documentation
   "EAVT index: datoms sorted by Entity, Attribute, Value, Tx.

The EAVT index is the primary index for 'give me everything about
this entity' queries.  EAVT-LOOKUP-ENTITY returns all datoms for a
given entity id.  EAVT-RANGE supports range scans over entity ids."))

(defpackage #:kairos/index/aevt
  (:use #:cl)
  (:export #:aevt-index
           #:aevt-tree
           #:make-aevt-index
           #:aevt-search
           #:aevt-range
           #:aevt-insert
           #:aevt-bulk-insert
           #:aevt-remove
           #:aevt-empty-p
           #:aevt-lookup-attribute)
  (:documentation
   "AEVT index: datoms sorted by Attribute, Entity, Value, Tx.

The AEVT index serves 'for this attribute, which entities have values'
queries.  AEVT-LOOKUP-ATTRIBUTE returns all datoms with a given
attribute name.  This is the workhorse for Datalog clauses of the
form (?e :attribute ?v)."))

(defpackage #:kairos/index/avet
  (:use #:cl)
  (:export #:avet-index
           #:avet-tree
           #:make-avet-index
           #:avet-search
           #:avet-range
           #:avet-insert
           #:avet-bulk-insert
           #:avet-remove
           #:avet-empty-p
           #:avet-lookup-value)
  (:documentation
   "AVET index: datoms sorted by Attribute, Value, Entity, Tx.

The AVET index supports 'which entities have this value for this
attribute' queries - the lookup pattern for unique attributes and
reverse references.  AVET-LOOKUP-VALUE returns all entities whose
given attribute equals a specific value."))

(defpackage #:kairos/index/vaet
  (:use #:cl)
  (:export #:vaet-index
           #:vaet-tree
           #:make-vaet-index
           #:vaet-search
           #:vaet-range
           #:vaet-insert
           #:vaet-bulk-insert
           #:vaet-remove
           #:vaet-empty-p
           #:vaet-lookup-ref)
  (:documentation
   "VAET index: datoms sorted by Value, Attribute, Entity, Tx.

The VAET index is the reverse index: 'who references this entity?'
It is built only for attributes declared :db.type/ref in the schema.
VAET-LOOKUP-REF returns all datoms whose value is a given entity id,
enabling reverse navigation without scanning the EAVT index."))

(defpackage #:kairos/transactor
  (:use #:cl)
  (:export #:transactor
           #:make-transactor
           #:transact
           #:transactor-group-commit-p
           #:tempid-p
           #:resolve-tempids
           #:transactor-next-entity-id
           #:add-tx-listener
           #:remove-tx-listener
           #:transactor-db
           #:transactor-wal
           #:transactor-schema
           #:transactor-indexes
           #:transactor-lease
           #:transactor-leader-p
           #:transactor-lease-holder-id
           #:acquire-lease
           #:release-lease
           #:renew-lease
           #:lease-expired-p
           #:lease-remaining
           #:lease-holder
           #:with-transaction
           #:*transactor*
           #:db
           #:db-as-of
           #:db-since
           #:db-history
           #:db-basis
           #:transaction-time #:transaction-at #:db-at-time #:db-diff
           #:db-latest-tx
           #:basis
           #:make-basis
           #:basis-tx-id
           #:basis-indexes
           #:basis-schema
           #:basis-stats
           #:basis-fulltext
           #:fold-into-stats
           #:fold-into-fulltext
           #:basis-index
           #:basis-empty-p
           #:basis-view
           #:make-basis-view
           #:basis-view-source
           #:basis-view-tx-min
           #:basis-view-tx-max
           #:basis-view-history-p
           #:basis-view-tx-id
           #:basis-view-schema
           #:basis-view-index
           #:basis-view-empty-p
           #:datom-in-view-p
           #:view-filter-datoms
           #:view-scan-datoms
           #:view-lookup-entity
           #:view-search-eavt
           #:view-range-eavt
           #:view-lookup-attribute
           #:view-lookup-value
           #:view-range-avet
           #:view-pull
           #:fulltext-search
           #:tokenize-string
           #:view-lookup-ref
           #:transactor-full-db
           #:tx-assert
           #:tx-retract
           #:*transaction-datoms*
           #:replay-wal
           #:apply-transaction)
  (:documentation
   "The transactor: single-writer, append-only, durable.

The transactor is the only component that accepts writes.  It
serializes transactions, appends them to the WAL, applies them to the
four indexes, and publishes the new database basis.  Peers read from
the published basis; they never write.

WITH-TRANSACTION wraps a body of datom assertions/retractions in an
atomic transaction.  On conflict (two writers, lease expiry) the
TRANSACTION-CONFLICT condition is signalled with a RETRY-TRANSACTION
restart, so callers can choose to retry or propagate.

DB-AS-OF returns a database view pinned to a past transaction,
DB-SINCE returns a view containing only datoms after a transaction,
and DB-HISTORY returns a view that includes all historical values
rather than just the current ones."))

(defpackage #:kairos/peer
  (:use #:cl #:kairos/cache #:kairos/transactor #:kairos/schema)
  (:export #:peer
           #:make-peer
           #:make-memcached-cache
           #:peer-db
           #:peer-cache
           #:peer-storage
           #:peer-transactor
           #:peer-schema
           #:peer-rules
           #:peer-connect
           #:peer-disconnect
           #:peer-sync
           #:peer-query
           #:peer-register-rule
           #:peer-fetch-block
           #:peer-fetch-block-verified
           #:peer-prefetch
           #:peer-cache-stats
           #:peer-connected-p
           #:*peer*)
  (:documentation
   "Peer: in-process reader with a segment cache.

A peer runs in the application process and caches index segments from
storage.  It executes queries locally against cached data, fetching
missing segments on demand.  Multiple peers can share storage and a
memcached instance for segment caching.

PEER-CONNECT attaches a peer to a storage backend (and optionally a
transactor for write-through).  PEER-QUERY executes a Datalog query
against the peer's current database basis.  PEER-SYNC pulls the latest
basis from storage so that the peer sees committed transactions."))

(defpackage #:kairos/query/parser
  (:use #:cl #:kairos/conditions)
  (:export #:parse-query
           #:parse-rule
           #:parse-clause
           #:query
           #:query-find
           #:query-where
           #:query-with
           #:query-in
           #:query-limit
           #:query-offset
           #:query-order-by
           #:clause
           #:make-clause
           #:clause-kind
           #:clause-data
           #:pattern
           #:make-pattern
           #:pattern-e
           #:pattern-a
           #:pattern-v
           #:predicate
           #:make-predicate
           #:predicate-op
           #:predicate-args
           #:not-clause
           #:make-not-clause
           #:not-clause-clause
           #:or-clause
           #:make-or-clause
           #:or-clause-clauses
           #:and-clause
           #:make-and-clause
           #:and-clause-clauses
           #:rule
           #:rule-head
           #:rule-body
           #:variable-p
           #:constant-p
           #:collect-variables
           #:collect-clause-variables)
  (:documentation
   "Datalog query parser.

PARSE-QUERY accepts a Datalog query as an s-expression and returns a
QUERY struct with structured :find, :where, :with, :in, :limit,
:offset, and :order-by components.  PARSE-RULE does the same for
rule definitions.

The query syntax is s-expression based:

  (q :select (?name ?email)
     :where ((?p :person/name ?name)
             (?p :person/email ?email)))

The parser validates variable usage, clause arity, and predicate
shapes, signalling QUERY-PARSE-ERROR with position context on
malformed input."))

(defpackage #:kairos/query/rules
  (:use #:cl #:kairos/conditions)
  (:export #:rule-db
           #:make-rule-db
           #:register-rule
           #:lookup-rule
           #:expand-rules
           #:rule-p
           #:recursive-rule-p)
  (:documentation
   "Rule storage and expansion.

Rules are reusable Datalog fragments.  A rule db maps rule names to
their definitions.  EXPAND-RULES inlines rule references into a query,
producing a flat clause list that the compiler can plan.  Recursive
rules are detected and marked so that the executor can use semi-naive
evaluation."))

(defpackage #:kairos/query/compiler
  (:use #:cl)
  (:export #:compile-query
           #:query-plan
           #:query-plan-operations
           #:query-plan-variables
           #:query-plan-constants
           #:make-query-plan
           #:query-plan-p
           #:plan-operations
           #:plan-variables
           #:plan-constants
           #:op
           #:op-scan
           #:op-scan-p
           #:op-scan-index-type
           #:op-scan-attribute
           #:op-scan-e-var
           #:op-scan-a-var
           #:op-scan-v-var
           #:op-scan-v-min
           #:op-scan-v-max
           #:op-scan-variables
           #:op-join
           #:make-op-join
           #:op-join-p
           #:op-join-left
           #:op-join-right
           #:op-join-join-vars
           #:op-filter
           #:op-filter-p
           #:op-filter-input
           #:op-filter-predicate
           #:op-project
           #:op-project-p
           #:op-project-input
           #:op-project-variables
           #:op-aggregate
           #:op-aggregate-p
           #:op-aggregate-input
           #:op-aggregate-group-vars
           #:op-aggregate-aggregates
           #:op-distinct
           #:op-distinct-p
           #:op-distinct-input
           #:op-sort
           #:op-sort-p
           #:op-sort-input
           #:op-sort-keys
           #:op-limit
           #:op-limit-p
           #:op-limit-input
           #:op-limit-limit
           #:op-limit-offset
           #:op-negation
           #:op-negation-p
           #:op-negation-input
           #:op-negation-negated
           #:op-index-type
           #:op-attribute
           #:op-variables)
  (:documentation
   "Query compiler: Datalog to join plan.

COMPILE-QUERY takes a parsed QUERY and produces a QUERY-PLAN - a tree
of operations (scans, joins, filters, projections, aggregates) that
the executor can evaluate.  Each scan operation is annotated with the
index (EAVT, AEVT, AVET, VAET) that serves it most cheaply.

The compiler does not choose join order; that is the planner's job.
The compiler's responsibility is correctness: every variable is
accounted for, every clause is translated, and the plan is type-correct
with respect to the schema."))

(defpackage #:kairos/query/planner
  (:use #:cl)
  (:export #:optimize-plan
           #:query-stats
           #:make-query-stats
           #:query-stats-attribute-cardinality
           #:query-stats-attribute-range
           #:query-stats-unique-attributes
           #:query-stats-total-datoms
           #:estimate-selectivity
           #:estimate-filter-selectivity
           #:find-pushable-scan
           #:collect-scans
           #:estimate-cardinality
           #:reorder-joins
           #:push-down-filters
           #:plan-cost
           #:*stats*)
  (:documentation
   "Query planner: join ordering and cost estimation.

The planner reorders joins and pushes down filters to minimize
intermediate result size.  ESTIMATE-SELECTIVITY uses schema statistics
(unique attributes, cardinality hints) to estimate how many datoms a
scan will produce.  REORDER-JOINS applies a greedy heuristic (most
selective first) to produce a left-deep join tree.

PLAN-COST returns an estimated row count for a plan, used to compare
alternative orderings.  Statistics are gathered during indexing and
stored alongside segments."))

(defpackage #:kairos/query/executor
  (:use #:cl)
  (:export #:stats-from-db
           #:*join-observer*
           #:explain-query #:execute-plan
           #:execute-plan-streaming
           #:execute-query
           #:result-rows
           #:result-columns
           #:result-stream
           #:result-stream-next
           #:result-stream-collect
           #:result-stream-for-each
           #:*default-batch-size*
           #:with-query-context
           #:query-context
           #:query-context-db
           #:query-context-rules
           #:query-context-stats)
  (:documentation
   "Query executor: evaluates a plan against a database.

EXECUTE-PLAN takes a QUERY-PLAN and a database basis and produces a
list of result rows.  The executor streams results where possible,
fetching index segments on demand through the peer's cache.

WITH-QUERY-CONTEXT establishes a dynamic context carrying the
database, rule db, and statistics, so that nested operations can
access them without explicit threading.  *DEFAULT-BATCH-SIZE* controls
how many datoms are fetched per segment read."))

(defpackage #:kairos/api
  (:use #:cl
        #:kairos/conditions
        #:kairos/datom
        #:kairos/schema
        #:kairos/cache
        #:kairos/storage/block
        #:kairos/storage/segment
        #:kairos/storage/wal
        #:kairos/storage/btree
        #:kairos/index/eavt
        #:kairos/index/aevt
        #:kairos/index/avet
        #:kairos/index/vaet
        #:kairos/transactor
        #:kairos/peer
        #:kairos/query/parser
        #:kairos/query/rules
        #:kairos/query/compiler
        #:kairos/query/planner
        #:kairos/query/executor)
  (:shadow #:transact #:db #:db-as-of #:db-since #:db-history #:db-basis
           #:with-transaction)
  (:shadow #:tx-assert #:tx-retract)
  (:shadow #:q)
  (:export ;; Core API
           #:connect
           #:disconnect
           #:transact
           #:transactor-group-commit-p
           #:tempid-p
           #:resolve-tempids
           #:transactor-next-entity-id
           #:add-tx-listener
           #:remove-tx-listener
           #:q
           #:q-first
           #:q-all
           #:entity
           #:touch
           ;; Database views
           #:db
           #:db-as-of
           #:db-since
           #:db-history
           #:db-basis
           #:transaction-time #:transaction-at #:db-at-time #:db-diff
           ;; Schema
           #:defattribute
           #:defschema
           ;; Transaction macros
           #:with-transaction
           #:tx-assert
           #:tx-retract
           #:with-db
           ;; Conditions
           #:kairos-error
           #:transaction-conflict
           #:query-error
           ;; Datom access
           #:datom
           #:make-datom
           #:datom-e
           #:datom-a
           #:datom-v
           #:datom-tx
           ;; Rule definition
           #:defrule
           ;; Internal dynamic vars (for testing)
           #:*peer*
           #:*transactor*
           #:*rule-db*)
  (:documentation
   "Public API for Kairos.

This package re-exports the symbols that application code is expected
to use.  Internal packages (kairos/storage/*, kairos/index/*, etc.)
are intentionally not re-exported; they are part of the implementation
and may change between versions.

Typical usage:

  (defparameter *schema*
    (kairos:defschema (:person/name :db.type/string :db.card/one)))
  (kairos:connect \"/path/to/db\" :schema *schema*)
  (kairos:transact (list (kairos:make-datom 1 :person/name \"Alice\")))
  (kairos:q :select (?name)
            :where ((?p :person/name ?name)))

The Q macro is the primary query entry point.  It parses, compiles,
plans, and executes a Datalog query in one call.  For repeated
queries, COMPILE-QUERY can be called once and the resulting plan
executed many times with different inputs."))

(defpackage #:kairos
  (:use #:cl)
  (:import-from #:kairos/api
                #:connect
                #:disconnect
                #:transact
           #:transactor-group-commit-p
           #:tempid-p
           #:resolve-tempids
           #:transactor-next-entity-id
           #:add-tx-listener
           #:remove-tx-listener
                #:q
                #:q-first
                #:q-all
                #:entity
                #:touch
                #:db
                #:db-as-of
                #:db-since
                #:db-history
                #:db-basis
                #:transaction-time #:transaction-at #:db-at-time #:db-diff
                #:defattribute
                #:defschema
                #:with-transaction
                #:tx-assert
                #:tx-retract
                #:with-db
                #:kairos-error
                #:transaction-conflict
                #:query-error
                #:datom
                #:make-datom
                #:datom-e
                #:datom-a
                #:datom-v
                #:datom-tx
                #:defrule)
  (:export #:connect
           #:disconnect
           #:transact
           #:transactor-group-commit-p
           #:tempid-p
           #:resolve-tempids
           #:transactor-next-entity-id
           #:add-tx-listener
           #:remove-tx-listener
           #:q
           #:q-first
           #:q-all
           #:entity
           #:touch
           #:db
           #:db-as-of
           #:db-since
           #:db-history
           #:db-basis
           #:transaction-time #:transaction-at #:db-at-time #:db-diff
           #:defattribute
           #:defschema
           #:with-transaction
           #:tx-assert
           #:tx-retract
           #:with-db
           #:kairos-error
           #:transaction-conflict
           #:query-error
           #:datom
           #:make-datom
           #:datom-e
           #:datom-a
           #:datom-v
           #:datom-tx
           #:defrule)
  (:documentation
   "Kairos - an immutable, time-traveling EAV database with Datalog.

KAIROS is the public package.  It re-exports the user-facing API from
KAIROS/API.  Application code should use only the KAIROS package;
internal sub-packages are implementation details.

See DESIGN.org for architecture and README.org for getting started."))

(defpackage #:kairos/tools/api-doc
  (:use #:cl)
  (:export #:generate)
  (:documentation
   "API documentation generator for Kairos.

GENERATE walks all KAIROS/* packages, introspects their exported
symbols, and writes an org-mode reference (docs/API.org) with each
symbol's signature and docstring.  Run it after every API change:

  sbcl --non-interactive \\
    --eval '(require :asdf)' \\
    --eval '(push #p\"./\" asdf:*central-registry*)' \\
    --eval '(asdf:load-system \"kairos\")' \\
    --eval '(asdf:load-system \"kairos/tools/api-doc\")' \\
    --load tools/api-doc.lisp \\
    --eval '(kairos/tools/api-doc:generate)'

Exported symbols without docstrings are flagged /Undocumented/ so the
gap is visible and pressure is maintained on self-documentation."))
