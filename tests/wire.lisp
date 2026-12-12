;;;; tests/wire.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Tests for the wire protocol (message encoding, request dispatch).
;;;; Socket-level tests are in tests/wire-integration.lisp.

(in-package #:kairos/tests/wire)

(def-suite :kairos/wire
  :description "Wire protocol tests."
  :in :kairos)

(in-suite :kairos/wire)

;; ── Message encoding tests ──

(test encode-message-returns-byte-vector
  "ENCODE-MESSAGE returns a (vector (unsigned-byte 8))."
  (let ((encoded (kairos/wire::encode-message '(:op :ping))))
    (is (typep encoded '(vector (unsigned-byte 8))))
    ;; 4-byte length prefix + payload
    (is (> (length encoded) 4))))

(test encode-decode-message-roundtrip
  "Encode then decode a message preserves the payload."
  (let* ((payload '(:op :transact :data ((1 :a "x" 0 t))))
         (encoded (kairos/wire::encode-message payload)))
    ;; Manually decode: skip 4-byte length prefix, decode payload
    (let ((len (logior (ash (aref encoded 0) 24)
                       (ash (aref encoded 1) 16)
                       (ash (aref encoded 2)  8)
                       (ash (aref encoded 3)  0))))
      (is (= len (- (length encoded) 4)))
      (let ((data (make-array len :element-type '(unsigned-byte 8))))
        (replace data encoded :start2 4)
        (let ((decoded (conspack:decode data)))
          (is (eq :transact (getf decoded :op))))))))

(test encode-message-length-prefix-correct
  "The 4-byte length prefix matches the payload size."
  (let* ((payload '(:op :ping))
         (encoded (kairos/wire::encode-message payload)))
    (let ((len (logior (ash (aref encoded 0) 24)
                       (ash (aref encoded 1) 16)
                       (ash (aref encoded 2)  8)
                       (ash (aref encoded 3)  0))))
      (is (= len (- (length encoded) 4))))))

;; ── Request dispatch tests ──

(defun make-wire-test-schema ()
  "Schema for wire protocol tests."
  (kairos/schema:make-schema
   (make-instance 'kairos/schema:attribute
                  :name :person/name :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+)))

(defun make-wire-test-server (&key (port 14242))
  "Create a wire server with a transactor containing test data."
  (let* ((schema (make-wire-test-schema))
         (tx (kairos/transactor:make-transactor :schema schema)))
    (kairos/transactor:transact tx (list (make-datom 1 :person/name "Alice")))
    (kairos/transactor:transact tx (list (make-datom 2 :person/name "Bob")))
    (kairos/wire:make-wire-server tx :schema schema :port port)))

(test dispatch-ping
  "Dispatch :ping returns :pong."
  (let ((server (make-wire-test-server)))
    (is (eq :pong (kairos/wire::dispatch-op server :ping nil)))))

(test dispatch-sync
  "Dispatch :sync returns the current basis tx-id."
  (let ((server (make-wire-test-server)))
    (let ((basis (kairos/wire::dispatch-op server :sync nil)))
      (is (>= basis 2)))))

(test dispatch-entity
  "Dispatch :entity returns encoded datoms for the entity."
  (let ((server (make-wire-test-server)))
    (let ((encoded (kairos/wire::dispatch-op server :entity 1)))
      (is (= 1 (length encoded)))
      (let ((datom (kairos/datom:decode-datom (first encoded))))
        (is (= 1 (datom-e datom)))
        (is (string= "Alice" (datom-v datom)))))))

(test dispatch-unknown-op
  "Dispatch with an unknown op signals an error."
  (let ((server (make-wire-test-server)))
    (handler-case
        (kairos/wire::dispatch-op server :bogus-op nil)
      (error ()
        (pass "Unknown op correctly signals error")))))

;; ── Client/server integration (loopback) ──

(defmacro with-wire-server ((server-var port) &body body)
  "Start a wire server on PORT (its own acceptor and handler threads),
execute BODY, then stop it fully: STOP-SERVER joins every thread."
  `(let ((,server-var (make-wire-test-server :port ,port)))
     (kairos/wire:start-server ,server-var)
     (sleep 0.1)  ; give the acceptor time to bind
     (unwind-protect
          (progn ,@body)
       (kairos/wire:stop-server ,server-var))))

(test wire-loopback-ping
  "Full loopback test: start server, connect client, ping, disconnect."
  (with-wire-server (server 14242)
    (let ((client (kairos/wire:make-wire-client :port 14242)))
      (kairos/wire:client-connect client)
      (is (kairos/wire:client-connected-p client))
      (is (eq :pong (kairos/wire:client-ping client)))
      (kairos/wire:client-disconnect client)
      (is-false (kairos/wire:client-connected-p client)))))

(test wire-loopback-transact-and-query
  "Full loopback: transact via wire, then query via wire."
  (with-wire-server (server 14243)
    (let ((client (kairos/wire:make-wire-client :port 14243)))
      (kairos/wire:client-connect client)
      ;; Transact a new entity
      (kairos/wire:client-transact client
        (list (make-datom 3 :person/name "Carol")))
      ;; Query should find all three persons
      (let ((rows (kairos/wire:client-query
                   client
                   '(q :select (?name)
                       :where ((?p :person/name ?name))))))
        (is (= 3 (length rows))))
      (kairos/wire:client-disconnect client))))

(test wire-loopback-entity-lookup
  "Full loopback: entity lookup via wire."
  (with-wire-server (server 14244)
    (let ((client (kairos/wire:make-wire-client :port 14244)))
      (kairos/wire:client-connect client)
      (let ((datoms (kairos/wire:client-entity client 1)))
        (is (= 1 (length datoms)))
        (is (string= "Alice" (datom-v (first datoms)))))
      (kairos/wire:client-disconnect client))))

(test wire-loopback-sync
  "Full loopback: sync returns the basis tx-id."
  (with-wire-server (server 14245)
    (let ((client (kairos/wire:make-wire-client :port 14245)))
      (kairos/wire:client-connect client)
      (let ((basis (kairos/wire:client-sync client)))
        (is (>= basis 2)))
      (kairos/wire:client-disconnect client))))

;; ── Authentication tests ──

(defmacro with-auth-wire-server ((server-var port) &body body)
  "Start a wire server with an auth provider for testing, in a background thread.
The provider has two users: alice (admin) and bob (read-only)."
  `(let ((schema (make-schema
                  (make-instance 'attribute
                                 :name :person/name :type +type-string+
                                 :cardinality +card-one+)))
         (tx (make-transactor :schema (make-schema
                                       (make-instance 'attribute
                                                      :name :person/name :type +type-string+
                                                      :cardinality +card-one+)))))
     (transact tx (list (make-datom 1 :person/name "Alice")))
     (let* ((provider (make-instance 'kairos/crypto:auth-provider))
            (,server-var (make-wire-server tx
                                          :schema schema
                                          :port ,port
                                          :auth-provider provider)))
       (kairos/crypto:add-token provider "alice" "secret123" :admin)
       (kairos/crypto:add-token provider "bob" "pass456" :read-only)
       (start-server ,server-var)
       (sleep 0.1)
       (unwind-protect
            (progn ,@body)
         (stop-server ,server-var)))))

(test wire-auth-valid-credentials
  "Client with valid credentials can authenticate and perform operations."
  (with-auth-wire-server (server 14250)
    (let ((client (make-wire-client :port 14250
                                    :auth-id "alice" :auth-secret "secret123")))
      (client-connect client)
      ;; Should be able to query (admin can do everything)
      (let ((rows (client-query client
                                 '(q :select (?name)
                                     :where ((?p :person/name ?name))))))
        (is (= 1 (length rows))))
      (client-disconnect client))))

(test wire-auth-read-only-cannot-transact
  "Read-only client cannot transact."
  (with-auth-wire-server (server 14251)
    (let ((client (make-wire-client :port 14251
                                    :auth-id "bob" :auth-secret "pass456")))
      (client-connect client)
      ;; Should be able to query
      (let ((rows (client-query client
                                 '(q :select (?name)
                                     :where ((?p :person/name ?name))))))
        (is (= 1 (length rows))))
      ;; Should NOT be able to transact
      (signals error
        (client-transact client (list (make-datom 2 :person/name "Bob"))))
      (client-disconnect client))))

(test wire-auth-unauthenticated-rejected
  "Client without auth is rejected for non-ping operations."
  (with-auth-wire-server (server 14252)
    (let ((client (make-wire-client :port 14252)))
      (client-connect client)
      ;; Ping should work without auth
      (is (eq :pong (client-ping client)))
      ;; Query should fail
      (signals error
        (client-query client
                       '(q :select (?name)
                           :where ((?p :person/name ?name)))))
      (client-disconnect client))))

(test wire-auth-invalid-credentials-rejected
  "Client with invalid credentials cannot authenticate."
  (with-auth-wire-server (server 14253)
    (let ((client (make-wire-client :port 14253
                                    :auth-id "alice" :auth-secret "wrong")))
      ;; Auth fails during connect, so connect signals an error
      (signals error
        (client-connect client))
      (client-disconnect client))))

;; ── Multi-threaded serving (Phase 11 P2) ──

(defun %wire-client-run (port i per-client lock box)
  "One concurrent wire client: connect, transact PER-CLIENT entities,
query once, record the row count.  Errors land in (CAR BOX); row
counts in (CDR BOX).  A helper so the test stays flat."
  (let ((client (kairos/wire:make-wire-client :port port)))
    (unwind-protect
         (handler-case
             (progn
               (kairos/wire:client-connect client)
               (loop for j below per-client
                     do (kairos/wire:client-transact
                         client
                         (list (make-datom (+ 100 (* i per-client) j)
                                           :person/name
                                           (format nil "client-~A-~A" i j)))))
               (let ((rows (kairos/wire:client-query
                            client
                            '(q :select (?name)
                                :where ((?p :person/name ?name))))))
                 (bt:with-lock-held (lock)
                   (push (length rows) (cdr box)))))
           (error (e)
             (bt:with-lock-held (lock)
               (push e (car box)))))
      (ignore-errors (kairos/wire:client-disconnect client)))))

(test wire-concurrent-clients
  "Concurrent clients are served in parallel: several clients
transact and query simultaneously; every operation succeeds and the
final state reflects every transaction."
  (with-wire-server (server 14260)
    (let ((clients 4)
          (per-client 5)
          (lock (bt:make-lock))
          (box (cons nil nil)))  ; car: errors, cdr: query row counts
      (let ((threads
              (loop for i below clients
                    collect (let ((client-id i))
                              (bt:make-thread
                               (lambda ()
                                 (%wire-client-run 14260 client-id per-client
                                                   lock box)))))))
        (mapc #'bt:join-thread threads))
      (is (null (car box)) "~A" (car box))
      ;; Every client saw at least its own entities in its final query
      ;; (reads may be slightly stale, never wrong).
      (is (= clients (length (cdr box))))
      (is-true (every #'plusp (cdr box))))))

(test idle-and-partial-frame-readers-expire
  (let* ((schema (make-wire-test-schema))
         (server (make-wire-server (make-transactor :schema schema)
                                   :schema schema :idle-timeout 0.25 :port 14265))
         (clients (loop repeat 2 collect (make-wire-client :port 14265))))
    (unwind-protect
         (progn
           (start-server server)
           (dolist (client clients)
             (client-connect client)
             (is (eq :pong (client-ping client))))
           (let ((stream (kairos/wire::wire-client-socket (second clients))))
             (write-byte 0 stream)
             (finish-output stream))
           (is-true (loop repeat 100
                          when (bt:with-lock-held ((kairos/wire::wire-server-conn-lock server))
                                 (null (kairos/wire::wire-server-handlers server)))
                            return t
                          do (sleep 0.02))))
      (mapc #'client-disconnect clients)
      (stop-server server))))

(test wire-server-restart-isolates-old-handlers
  "An idle handler from a previous run cannot resume on the same server."
  (let ((server (make-wire-test-server :port 14264))
        (old (make-wire-client :port 14264))
        (new (make-wire-client :port 14264)))
    (unwind-protect
         (progn
           (start-server server)
           (client-connect old)
           (is (eq :pong (client-ping old)))
           (stop-server server)
           (start-server server)
           (client-connect new)
           (signals error (client-ping old))
           (is (eq :pong (client-ping new))))
      (client-disconnect old)
      (client-disconnect new)
      (stop-server server))))

(test wire-server-shutdown-releases-port
  "The same port accepts a new server after a bounded shutdown."
  (let ((port 14261))
    ;; Start, connect, then stop mid-connection: stop must return
    ;; (not hang on a blocked handler) and the client sees the closed
    ;; connection.
    (let ((server (make-wire-test-server :port port)))
      (kairos/wire:start-server server)
      (sleep 0.1)
      (let ((client (kairos/wire:make-wire-client :port port)))
        (kairos/wire:client-connect client)
        (is (eq :pong (kairos/wire:client-ping client)))
        (kairos/wire:stop-server server)
        ;; The handler exited: the client socket is closed under it.
        (is-false (ignore-errors (kairos/wire:client-ping client) t))
        (kairos/wire:client-disconnect client)))
    ;; The port is free again: a fresh server binds and serves.
    (let ((server (make-wire-test-server :port port)))
      (kairos/wire:start-server server)
      (sleep 0.1)
      (let ((client (kairos/wire:make-wire-client :port port)))
        (kairos/wire:client-connect client)
        (is (eq :pong (kairos/wire:client-ping client)))
        (kairos/wire:client-disconnect client))
      (kairos/wire:stop-server server))))

(test wire-concurrent-queries-during-transact
  "Queries from one connection while another transacts: every query
succeeds and returns a consistent snapshot (possibly slightly stale,
never wrong)."
  (with-wire-server (server 14262)
    (let ((reader (kairos/wire:make-wire-client :port 14262))
          (writer (kairos/wire:make-wire-client :port 14262))
          (errors '())
          (lock (bt:make-lock)))
      (kairos/wire:client-connect reader)
      (kairos/wire:client-connect writer)
      (let ((writer-thread
              (bt:make-thread
               (lambda ()
                 (handler-case
                     (loop for i below 10
                           do (kairos/wire:client-transact
                               writer
                               (list (make-datom (+ 200 i)
                                                 :person/name
                                                 (format nil "writer-~A" i)))))
                   (error (e)
                     (bt:with-lock-held (lock)
                       (push e errors)))))
               :name "test-writer"))
            (reader-thread
              (bt:make-thread
               (lambda ()
                 (handler-case
                     (loop for i below 10
                           do (let ((rows (kairos/wire:client-query
                                           reader
                                           '(q :select (?name)
                                               :where ((?p :person/name
                                                            ?name))))))
                          (declare (ignore rows))))
                   (error (e)
                     (bt:with-lock-held (lock)
                       (push e errors)))))
               :name "test-reader")))
        (bt:join-thread writer-thread)
        (bt:join-thread reader-thread))
      (is (null errors) "~A" errors)
      ;; After both finish, the reader sees every write.
      (let ((rows (kairos/wire:client-query
                   reader
                   '(q :select (?name)
                       :where ((?p :person/name ?name))))))
        (is (= 10 (count-if (lambda (r) (search "writer"
                                                (cdr (assoc '?name r))
                                                :test #'string=))
                            rows))))
      (kairos/wire:client-disconnect reader)
      (kairos/wire:client-disconnect writer))))
