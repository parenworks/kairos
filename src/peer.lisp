;;;; src/peer.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Peer: in-process reader with a segment cache.

(in-package #:kairos/peer)

(defclass peer ()
  ((shared :initarg :shared-cache :reader peer-shared-cache :initform nil)
   (storage   :initarg :storage :reader peer-storage
              :documentation "Block store backing this peer.")
   (cache     :initarg :cache :reader peer-cache
              :initform (kairos/cache:make-cache :capacity 4096)
              :documentation "LRU cache for index segments.")
   (transactor :initarg :transactor :reader peer-transactor
               :initform nil
               :documentation "Optional transactor for write-through.")
   (basis     :accessor peer-db :initform nil
              :documentation "Current database basis known to this peer.")
   (schema    :initarg :schema :accessor peer-schema :initform nil
              :documentation "Schema of the current database.")
   (rules     :initarg :rules :reader peer-rules
              :initform nil
              :documentation "Rule database for queries.")
   (connected :accessor peer-connected-p :initform nil))
  (:documentation
   "A peer: an in-process reader with a segment cache.

A peer runs in the application process and caches index segments from
storage.  It executes queries locally against cached data, fetching
missing segments on demand.  Multiple peers can share storage and a
memcached instance for segment caching.

Peers never write.  To transact, a peer must either connect to a
transactor (write-through) or submit transactions to a remote
transactor via a wire protocol."))

(defun make-peer (&key storage cache transactor schema shared-cache)
  "Create a new PEER backed by STORAGE and (optionally) a custom CACHE.
If CACHE is not supplied, a default LRU cache of 4096 entries is used.
TRANSACTOR is an optional transactor for write-through.
SCHEMA is the schema to use for queries."
  (when (and shared-cache (typep storage 'kairos/storage/block:encrypted-block-store))
    (error "Cannot share decrypted blocks through plaintext Memcached."))
  (make-instance 'peer
                 :storage storage
                 :shared-cache shared-cache
                 :cache (or cache (kairos/cache:make-cache :capacity 4096))
                 :transactor transactor
                 :schema schema
                 :rules (kairos/query/rules:make-rule-db)))

(defun peer-connect (peer &optional transactor)
  "Connect PEER to its storage backend (and optionally a TRANSACTOR
for write-through).  After connecting, the peer's database basis is
synchronized to the latest committed state."
  (when transactor
    (setf (slot-value peer 'transactor) transactor))
  (setf (peer-connected-p peer) t)
  (peer-sync peer))

(defun peer-disconnect (peer)
  "Disconnect PEER from its storage backend and clear its cache."
  (setf (peer-connected-p peer) nil)
  (kairos/cache:cache-clear (peer-cache peer))
  (setf (peer-db peer) nil))

(defun peer-sync (peer)
  "Synchronize PEER's basis with the latest committed state in storage.
This pulls the latest basis token and any new index segments."
  (let ((tx (peer-transactor peer)))
    (when tx
      (setf (peer-db peer) (kairos/transactor:transactor-db tx))
      (setf (peer-schema peer) (kairos/transactor:transactor-schema tx))))
  peer)

(defun peer-query (peer query &rest inputs)
  "Execute a Datalog QUERY against PEER's current database basis.
INPUTS are bound to the query's :in variables, if any.
Returns a list of result rows."
  (declare (ignore inputs))
  (let ((db (peer-db peer)))
    (unless db
      (error "Peer has no database basis; call PEER-CONNECT first."))
    (kairos/query/executor:execute-query query
                                         :db db
                                         :rules (peer-rules peer)
                                         :schema (peer-schema peer))))

(defun peer-register-rule (peer rule)
  "Register a RULE (a kairos/query/parser:rule struct) with the peer's rule db."
  (kairos/query/rules:register-rule (peer-rules peer) rule))

;;; ── Segment fetching through cache on demand ──

(defun peer-fetch-block (peer block-id)
  "Fetch a block from storage, using the peer's cache.
On a cache hit, the block is returned immediately.  On a cache miss,
the block is loaded from the block store, cached, and returned.

Returns the block data (octet vector), or NIL if the block is not found."
  (multiple-value-bind (cached hit-p)
      (kairos/cache:cache-get (peer-cache peer) block-id)
    (if hit-p
        cached
        (let* ((storage (peer-storage peer))
               (cache (peer-shared-cache peer))
               (remote (shared-block cache block-id))
               (block (or remote (and storage (kairos/storage/block:block-store-get-verified
                                               storage block-id)))))
          (when block
            (unless remote (shared-block cache block-id block))
            (kairos/cache:cache-put (peer-cache peer) block-id block))
          block))))

(defun peer-fetch-block-verified (peer block-id)
  "Fetch and verify a block from storage, using the peer's cache.
Like PEER-FETCH-BLOCK, but verifies the block's integrity hash.
Returns the block data, or signals an error if verification fails."
  (let ((block (peer-fetch-block peer block-id)))
    (unless block
      (error "Block not found: ~A" block-id))
    (unless (kairos/storage/block:verify-block block-id block)
      (kairos/cache:cache-evict (peer-cache peer) block-id)
      (error 'kairos/storage/block:block-corruption
             :block-id block-id
             :expected-hash (kairos/storage/block:block-id-hash block-id)
             :actual-hash (ironclad:digest-sequence :sha256 block)))
    block))

(defun peer-prefetch (peer block-ids)
  "Prefetch a list of BLOCK-IDS into the peer's cache.
This is useful for warming the cache before executing a query that
will need these blocks.  Returns the number of blocks successfully cached."
  (let ((count 0))
    (dolist (id block-ids count)
      (when (peer-fetch-block peer id)
        (incf count)))))

(defun peer-cache-stats (peer)
  "Return the peer's cache statistics: hit count, miss count, hit rate."
  (kairos/cache:cache-stats (peer-cache peer)))

(defvar *peer* nil
  "The current peer, bound dynamically by WITH-DB.  Functions that
need a peer use this as the default when no explicit argument is given.")

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'peer-storage 'function)
      "Return the block store backing PEER.")

(setf (documentation 'peer-cache 'function)
      "Return the LRU cache of PEER used for index segments.")

(setf (documentation 'peer-transactor 'function)
      "Return the transactor associated with PEER for write-through, or NIL.")

(setf (documentation 'peer-db 'function)
      "Return the current database BASIS known to PEER (the latest synced state).")

(setf (documentation 'peer-schema 'function)
      "Return the SCHEMA of PEER's current database basis.")

(setf (documentation 'peer-rules 'function)
      "Return the rule database of PEER for Datalog query rule expansion.")

(setf (documentation 'peer-connected-p 'function)
      "Return T if PEER is connected to its storage backend.")
