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

(defun start-server-thread (server)
  "Start a background thread that accepts and handles connections.
Returns the thread.  The thread runs until the server is stopped."
  (bt:make-thread
   (lambda ()
     (handler-case
         (loop while (kairos/wire:wire-server-running-p server)
               do (kairos/wire:accept-and-handle server))
       (error () nil)))   ; socket closed when server stops
   :name "kairos-wire-server"))

(defmacro with-wire-server ((server-var port) &body body)
  "Start a wire server on PORT in a background thread, execute BODY,
then clean up."
  `(let ((,server-var (make-wire-test-server :port ,port)))
     (kairos/wire:start-server ,server-var)
     (let ((thread (start-server-thread ,server-var)))
       (sleep 0.1)  ; give server time to start
       (unwind-protect
            (progn ,@body)
         (kairos/wire:stop-server ,server-var)
         ;; Don't join - the thread may be blocked on accept.
         ;; Closing the socket will eventually unblock it.
         (bt:destroy-thread thread)))))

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
       (let ((thread (start-server-thread ,server-var)))
         (sleep 0.1)
         (unwind-protect
              (progn ,@body)
           (stop-server ,server-var)
           (bt:destroy-thread thread))))))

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
