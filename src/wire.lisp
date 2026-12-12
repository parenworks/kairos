;;;; src/wire.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Wire protocol for remote peers using iolib and cl-conspack.
;;;;
;;;; The wire protocol allows peers to connect to a remote transactor
;;;; over TCP.  The protocol is request-response with cl-conspack
;;;; encoding for compact, typed binary serialization.
;;;;
;;;; Message format:
;;;;   [4 bytes: message length (big-endian)] [payload bytes]
;;;;
;;;; Payload is cl-conspack encoded.  Each message is a plist:
;;;;
;;;;   Request:  (:op . operation) (:data . data)
;;;;   Response: (:ok . t/nil) (:data . result) (:error . message)
;;;;
;;;; Operations:
;;;;   :auth      - authenticate (id + secret), returns role
;;;;   :transact   - submit a list of datoms, returns new basis
;;;;   :query      - execute a query, returns result rows
;;;;   :sync       - get the current basis token
;;;;   :db-as-of   - get a basis pinned to a tx-id
;;;;   :db-since   - get a basis since a tx-id
;;;;   :entity     - lookup entity by id
;;;;   :schema     - get the current schema
;;;;   :ping       - health check
;;;;
;;;; Security:
;;;;   When :tls is enabled, the server wraps accepted connections with
;;;;   cl+ssl, providing encrypted transport.  When :auth-provider is
;;;;   set, clients must authenticate before any operation other than
;;;;   :ping and :auth.  Authorization is role-based: :admin can do
;;;;   everything, :read-write can read and write, :read-only can only
;;;;   read.

(in-package #:kairos/wire)

(defparameter *default-port* 4242
  "Default TCP port for the Kairos wire protocol.")

(defparameter *default-host* "127.0.0.1"
  "Default bind address for the Kairos wire protocol.")

(defparameter *message-max-size* (* 16 1024 1024)
  "Maximum message size in bytes (16 MB).  Messages larger than this
are rejected to prevent denial of service.")

;; ── Encoding / decoding ──

(defun encode-message (payload)
  "Encode PAYLOAD (a plist) as a length-prefixed cl-conspack byte vector."
  (let ((data (conspack:encode payload)))
    (let ((len (length data))
          (buf (make-array (+ 4 (length data))
                           :element-type '(unsigned-byte 8))))
      (setf (aref buf 0) (ldb (byte 8 24) len))
      (setf (aref buf 1) (ldb (byte 8 16) len))
      (setf (aref buf 2) (ldb (byte 8  8) len))
      (setf (aref buf 3) (ldb (byte 8  0) len))
      (replace buf data :start1 4)
      buf)))

(defun decode-message (stream)
  "Read a length-prefixed message from STREAM (a binary stream).
Returns the decoded payload (a plist), or NIL on EOF."
  (let ((len-bytes (make-array 4 :element-type '(unsigned-byte 8))))
    (let ((read (read-sequence len-bytes stream)))
      (when (< read 4)
        (return-from decode-message nil)))
    (let ((len (logior (ash (aref len-bytes 0) 24)
                       (ash (aref len-bytes 1) 16)
                       (ash (aref len-bytes 2)  8)
                       (ash (aref len-bytes 3)  0))))
      (when (> len *message-max-size*)
        (error "Message too large: ~A bytes (max ~A)" len *message-max-size*))
      (let ((data (make-array len :element-type '(unsigned-byte 8))))
        (unless (= len (read-sequence data stream))
          (error "Incomplete wire message."))
        (conspack:decode data)))))

;; ── Server ──

(defclass wire-server ()
  ((transactor :initarg :transactor :reader wire-server-transactor
               :documentation "The transactor backing this server.")
   (schema :initarg :schema :reader wire-server-schema
           :documentation "Schema for query compilation.")
   (rules :initarg :rules :reader wire-server-rules
          :initform nil
          :documentation "Rule database for queries.")
   (host :initarg :host :reader wire-server-host
         :initform *default-host*)
   (port :initarg :port :reader wire-server-port
         :initform *default-port*)
   (socket :accessor wire-server-socket :initform nil
           :documentation "The listening socket.")
   (running :accessor wire-server-running-p :initform nil)
   (idle-timeout :initarg :idle-timeout :reader wire-server-idle-timeout
                 :documentation "Seconds allowed for a handshake or one complete request.")
   (tls :initarg :tls :reader wire-server-tls
        :initform nil
        :documentation "TLS configuration.  When non-NIL, accepted
connections are wrapped with cl+ssl.  Should be a plist:
  (:cert-file \"/path/to/cert.pem\" :key-file \"/path/to/key.pem\")
When NIL, connections are plaintext TCP (for testing only).")
   (auth-provider :initarg :auth-provider :reader wire-server-auth-provider
                  :initform nil
                  :documentation "KAIROS/CRYPTO:AUTH-PROVIDER for
client authentication.  When non-NIL, clients must send an :auth
request with valid credentials before any other operation.  When NIL,
no authentication is required (for testing or trusted networks).")
   (acceptor :accessor wire-server-acceptor :initform nil
             :documentation "The acceptor thread: accepts connections
until the server stops, handling each on its own thread.")
   (conn-lock :reader wire-server-conn-lock
             :initform (bt:make-lock "wire-connections")
             :documentation "Mutex guarding the CONNECTIONS and
HANDLERS registries.  Never held while joining a thread.")
   (connections :accessor wire-server-connections :initform nil
                :documentation "Live client sockets, for shutdown.  A
handler thread registers its socket on start and removes it on exit.")
   (handlers :accessor wire-server-handlers :initform nil
             :documentation "Live connection-handler threads.  A
handler registers itself on start and removes itself on exit.")
   (result-cache :accessor wire-server-result-cache :initform nil
     :documentation "The query result cache: an equal hash of
(query-form . tx-id) to result rows, cleared whenever the basis
tx-id moves. Enabled by :RESULT-CACHE-CAPACITY > 0 (default 256).")
   (cache-basis :accessor wire-server-cache-basis :initform nil)
   (result-cache-capacity :initarg :result-cache-capacity
     :reader wire-server-result-cache-capacity :initform 256
     :documentation "The result cache entry bound; a full cache is
cleared wholesale (the tx-id generation clear is the real
invalidation).")
   (metrics :initarg :metrics :reader wire-server-metrics
     :initform (kairos/metrics:make-metrics)
     :documentation "Operational counters and the slow-query log for
this server."))
  (:documentation
   "A wire protocol server that exposes a transactor over TCP.
Remote peers can connect to submit transactions, execute queries, and
sync their basis.

START-SERVER accepts connections on a dedicated thread and handles
each connection on its own thread, so concurrent clients query in
parallel (the immutable data model makes the read path lock-free).
STOP-SERVER releases the listening port. Idle handlers exit at their
read deadline or on the next request, even after a restart.

When TLS is configured, connections are encrypted.  When an auth
provider is configured, clients must authenticate before performing
any operation."))

(defun make-wire-server (transactor &key schema rules host port tls
                                         auth-provider
                                         (idle-timeout 60)
                                         (result-cache-capacity 256)
                                         metrics)
  "Create a WIRE-SERVER backed by TRANSACTOR.
SCHEMA is used for query compilation.  RULES is the rule database.
HOST and PORT specify the bind address (defaults: 127.0.0.1:4242).

TLS is a plist (:cert-file :key-file) for encrypted transport.
AUTH-PROVIDER is a KAIROS/CRYPTO:AUTH-PROVIDER for client authentication.
When either is NIL, the corresponding security feature is disabled."
  (check-type idle-timeout (real (0) *))
  (make-instance 'wire-server
                 :idle-timeout idle-timeout
                 :transactor transactor
                 :schema schema
                 :rules rules
                 :host (or host *default-host*)
                 :port (or port *default-port*)
                 :tls tls
                 :auth-provider auth-provider
                 :result-cache-capacity result-cache-capacity
                 :metrics (or metrics (kairos/metrics:make-metrics))))

(defun start-server (server)
  "Start the wire SERVER listening on its configured host:port.

Spawns an acceptor thread that accepts connections until the server
stops, handling each connection on its own thread.  Returns the
server. Call STOP-SERVER for a bounded drain before restarting."
  (when (wire-server-running-p server)
    (error "Server is already running."))
  (let ((socket (iolib:make-socket :connect :passive
                                    :address-family :ipv4
                                    :type :stream)))
    (iolib:bind-address socket iolib:+ipv4-loopback+
                        :port (wire-server-port server)
                        :reuse-address t)
    (iolib:listen-on socket :backlog 16)
    (setf (wire-server-socket server) socket
          (wire-server-connections server) nil
          (wire-server-handlers server) nil
          (wire-server-cache-basis server) nil
          (wire-server-result-cache server)
          (when (plusp (wire-server-result-cache-capacity server))
            (make-hash-table :test 'equal))
          (wire-server-running-p server) t
          (wire-server-acceptor server)
          (bt:make-thread (lambda () (accept-loop server socket))
                          :name "kairos-wire-acceptor"))
    server))

(defun serving-p (server listener)
  "The listening socket object identifies a single run, even if its fd is reused."
  (and (wire-server-running-p server) (eq listener (wire-server-socket server))))

(defun handle-connection (server listener client)
  "Handle one accepted CLIENT connection on the current thread.
Registers the connection and this thread, serves the client, and
always deregisters and closes.  A connection accepted in the instant
the server stops exits here rather than serving."
  (let ((thread (bt:current-thread)))
    (kairos/metrics:record-connection (wire-server-metrics server))
    (bt:with-lock-held ((wire-server-conn-lock server))
      (push client (wire-server-connections server))
      (push thread (wire-server-handlers server)))
    (unwind-protect
         (when (serving-p server listener)
           (handler-case
               (let ((stream (sb-ext:with-timeout (wire-server-idle-timeout server)
                               (wrap-server-stream server client))))
                 (handle-client server stream listener))
             (sb-ext:timeout () nil)
             ;; A closed socket (stop-server) or any handler error:
             ;; the unwind-protect below still cleans up.
             (error () nil)))
      (ignore-errors (close client))
      (bt:with-lock-held ((wire-server-conn-lock server))
        (setf (wire-server-connections server)
              (delete client (wire-server-connections server) :test #'eq))
        (setf (wire-server-handlers server)
              (delete thread (wire-server-handlers server) :test #'eq))))))

(defun accept-loop (server listener)
  "The acceptor: accept connections until the server stops, handling
each on its own thread.  Exits when STOP-SERVER closes the listening
socket."
  (loop while (serving-p server listener)
        do (handler-case
               (let ((client (iolib:accept-connection listener)))
                 (when client
                   (if (serving-p server listener)
                       (bt:make-thread
                        (lambda () (handle-connection server listener client))
                        :name "kairos-wire-connection")
                       (close client))))
             ;; The listening socket closed underneath us: stop-server.
             (error ()
               (return-from accept-loop nil)))))

(defun stop-server (server)
  "Stop the wire SERVER: stop accepting, then wait a bounded time for
connection handlers to exit on their own and abandon any that remain.

Why no socket operations and no joins here: iolib blocking reads
hardcode an infinite wait and cannot be interrupted from another
thread (neither close nor shutdown wakes the poll, and the closed
descriptor can be reused by the OS under the sleeping poll, hanging
it forever). So STOP-SERVER never touches a client socket. Handlers
exit themselves: the running check at the top of their request loop
refuses the next request, and a disconnecting client ends them with
EOF. Idle reads have a deadline enforced by the handler thread.
The listening socket IS closed here: the
acceptor exits through the poke connection below and the loop
condition, and the port is released synchronously.

Returns the SERVER; it can be started again with START-SERVER."
  ;; Stop accepting first.
  (setf (wire-server-running-p server) nil)
  ;; Wake the acceptor: a thread blocked in accept(2) is not woken by
  ;; closing the listening socket, so connect to our own port once.
  (when (wire-server-socket server)
    (ignore-errors
      (let ((poke (iolib:make-socket :connect :active
                                     :address-family :ipv4
                                     :type :stream
                                     :remote-host (wire-server-host server)
                                     :remote-port (wire-server-port server))))
        (close poke)))
    (ignore-errors (close (wire-server-socket server)))
    (setf (wire-server-socket server) nil))
  ;; Bounded drain: in-flight handlers finish their current request
  ;; and exit at the running check; idle handlers exit on their
  ;; client's next request or disconnect. What remains after the grace
  ;; period is abandoned, not killed: it is doomed and harmless.
  (let ((deadline (+ (get-universal-time) 2)))
    (loop while (and (bt:with-lock-held ((wire-server-conn-lock server))
                       (wire-server-handlers server))
                     (< (get-universal-time) deadline))
          do (sleep 0.05)))
  (setf (wire-server-acceptor server) nil)
  server)

(defun accept-and-handle (server)
  "Accept one connection and handle requests until the client
disconnects, then close.  This is a blocking call, run in the caller's
thread; it does NOT spawn a connection thread (START-SERVER's
acceptor does that).  Kept for single-connection and manual use.
Returns NIL when the server socket has been closed."
  (handler-case
      (let ((listener (wire-server-socket server)))
        (let ((client (and listener (iolib:accept-connection listener))))
          (when client
            (unwind-protect
                 (let ((stream (wrap-server-stream server client)))
                   (handle-client server stream listener))
              (close client)))))
    (error () nil)))  ; socket closed or other error - exit gracefully

(defun wrap-server-stream (server socket)
  "Wrap SOCKET with TLS if the server has TLS configured.
Returns a stream suitable for reading/writing messages."
  (let ((tls-config (wire-server-tls server)))
    (if tls-config
        (cl+ssl:make-ssl-server-stream socket
                                       :certificate (getf tls-config :cert-file)
                                       :key (getf tls-config :key-file))
        socket)))

(defun handle-client (server stream listener)
  "Handle requests from a client STREAM until disconnection.
Tracks per-connection authentication state.  When an auth provider is
configured, only :ping and :auth are allowed before authentication."
  (let ((auth-role nil))
    (loop
      ;; Bound the whole frame, not query execution or transaction durability.
      (let ((request (handler-case
                         (sb-ext:with-timeout (wire-server-idle-timeout server)
                           (decode-message stream))
                       (sb-ext:timeout () nil))))
        (unless request
          (return))
        ;; A stopped server serves nothing: the request that woke us
        ;; is refused (no reply) and the connection closes. iolib
        ;; readers cannot be interrupted from another thread (its
        ;; blocking reads hardcode an infinite wait), so handlers
        ;; notice the stop on their next request or on EOF and exit
        ;; by themselves; STOP-SERVER never touches their sockets.
        (unless (serving-p server listener)
          (return))
        (let* ((op (getf request :op))
               (data (getf request :data))
               (response
                 (cond
                   ;; :ping is always allowed
                   ((eq op :ping)
                    (handle-request server request))
                   ;; :auth is always allowed (and sets the auth role)
                   ((eq op :auth)
                    (let ((result (handle-auth server data)))
                      (when result
                        (setf auth-role result))
                      (if result
                          (list :ok t :data (list :role auth-role))
                          (list :ok nil :error "Authentication failed"))))
                   ;; No auth provider: all operations allowed
                   ((null (wire-server-auth-provider server))
                    (handle-request server request))
                   ;; Auth provider set but client not authenticated
                   ((null auth-role)
                    (list :ok nil :error "Not authenticated"))
                   ;; Client authenticated: check authorization
                   (t
                    (let ((required-role (op-required-role op)))
                      (if (kairos/crypto:role-allows-p auth-role required-role)
                          (handle-request server request)
                          (list :ok nil :error
                                (format nil "Insufficient privileges: ~A requires ~A"
                                        op required-role))))))))
          (write-sequence (encode-message response) stream)
          (finish-output stream))))))

(defun handle-auth (server data)
  "Authenticate a client using the server's auth provider.
DATA is a plist (:id \"alice\" :secret \"password\").
Returns the authenticated role on success, NIL on failure."
  (let ((provider (wire-server-auth-provider server)))
    (when provider
      (let ((id (getf data :id))
            (secret (getf data :secret)))
        (let ((token (kairos/crypto:authenticate provider id secret)))
          (when token
            (kairos/crypto:auth-token-role token)))))))

(defun op-required-role (op)
  "Return the minimum role level required for operation OP.
  :admin  - only :admin
  :write  - :admin or :read-write
  :read   - :admin, :read-write, or :read-only"
  (case op
    ((:transact) :write)
    ((:query :sync :db-as-of :db-since :entity :schema) :read)
    (otherwise :admin)))

(defun handle-request (server request)
  "Process a single REQUEST plist and return a response plist."
  (handler-case
      (let ((op (getf request :op))
            (data (getf request :data)))
        (let ((result (dispatch-op server op data)))
          (list :ok t :data result)))
    (error (e)
      (list :ok nil :error (princ-to-string e)))))

(defun serve-query (server tx query-form schema)
  "Answer one :query through the result cache and the metrics.

The cache is keyed by (query-form . basis-tx-id) in an equal hash:
identical queries on an unchanged basis return the stored rows, and a
new transaction clears the whole table (the generation invalidation:
no entry can outlive the basis it was computed against). Cache hits
and misses are counted; every execution is timed and slow queries
land in the slow-query log."
  (let* ((cache (wire-server-result-cache server))
         (metrics (wire-server-metrics server))
         (db (kairos/transactor:transactor-db tx))
         (key (cons query-form (kairos/transactor:basis-tx-id db))))
    (when cache
      (bt:with-lock-held ((wire-server-conn-lock server))
        (when (and (eq db (kairos/transactor:transactor-db tx))
                   (not (eq db (wire-server-cache-basis server))))
          (clrhash cache)
          (setf (wire-server-cache-basis server) db))
        (multiple-value-bind (rows found) (gethash key cache)
          (when found
            (kairos/metrics:record-cache-hit metrics)
            (return-from serve-query rows))
          (kairos/metrics:record-cache-miss metrics))))
    (let* ((start (kairos/metrics:now-seconds))
           (result (kairos/query/executor:execute-query
                    query-form :db db :rules (wire-server-rules server) :schema schema)))
      (kairos/metrics:record-query metrics (- (kairos/metrics:now-seconds) start) query-form)
      (when cache
        (bt:with-lock-held ((wire-server-conn-lock server))
          ;; A slow reader must not roll a newer generation back.
          (when (eq db (wire-server-cache-basis server))
            (when (>= (hash-table-count cache) (wire-server-result-cache-capacity server))
              (clrhash cache))
            (setf (gethash key cache) result))))
      result)))

(defun dispatch-op (server op data)
  "Dispatch operation OP with DATA on SERVER.  Returns the result."
  (let ((tx (wire-server-transactor server))
        (schema (wire-server-schema server)))
    (case op
      (:ping
       :pong)
      (:transact
       (let* ((datoms (mapcar #'kairos/datom:decode-datom data))
              (view (kairos/transactor:transact tx datoms)))
         (kairos/metrics:record-transact (wire-server-metrics server)
                                         (length datoms))
         (kairos/transactor:basis-tx-id view)))
      (:query
       (serve-query server tx data schema))
      (:sync
       (kairos/transactor:db-basis tx))
      (:db-as-of
       (kairos/transactor:db-as-of
        (kairos/transactor:transactor-db tx) data))
      (:db-since
       (kairos/transactor:db-since
        (kairos/transactor:transactor-db tx) data))
      (:entity
       (let ((datoms (kairos/transactor:view-lookup-entity
                      (kairos/transactor:transactor-db tx) data)))
         (mapcar #'kairos/datom:encode-datom datoms)))
      (:schema
       schema)
      (otherwise
       (error "Unknown operation: ~A" op)))))

;; ── Client ──

(defclass wire-client ()
  ((host :initarg :host :reader wire-client-host
         :initform *default-host*)
   (port :initarg :port :reader wire-client-port
         :initform *default-port*)
   (socket :accessor wire-client-socket :initform nil)
   (tls :initarg :tls :reader wire-client-tls
        :initform nil
        :documentation "When T, connect with TLS.")
   (auth-id :initarg :auth-id :reader wire-client-auth-id
            :initform nil
            :documentation "Client identity for authentication.")
   (auth-secret :initarg :auth-secret :reader wire-client-auth-secret
                :initform nil
                :documentation "Client secret for authentication."))
  (:documentation
   "A wire protocol client that connects to a remote Kairos server.
When :tls is T, the connection is encrypted with cl+ssl.  When
:auth-id and :auth-secret are provided, the client authenticates
immediately after connecting."))

(defun make-wire-client (&key host port tls auth-id auth-secret)
  "Create a WIRE-CLIENT targeting HOST:PORT (defaults: 127.0.0.1:4242).
When TLS is T, the connection uses TLS.  When AUTH-ID and AUTH-SECRET
are provided, the client authenticates on connect."
  (make-instance 'wire-client
                 :host (or host *default-host*)
                 :port (or port *default-port*)
                 :tls tls
                 :auth-id auth-id
                 :auth-secret auth-secret))

(defun client-connect (client)
  "Connect CLIENT to its target server.  Returns the client.
When TLS is enabled, wraps the socket with cl+ssl.  When auth
credentials are set, sends an :auth request immediately after
connecting."
  (let ((socket (iolib:make-socket :connect :active
                                    :address-family :ipv4
                                    :type :stream
                                    :remote-host (wire-client-host client)
                                    :remote-port (wire-client-port client))))
    (setf (wire-client-socket client)
          (if (wire-client-tls client)
              (cl+ssl:make-ssl-client-stream socket
                                              :verify nil  ; TODO: add CA cert verification
                                              :hostname (wire-client-host client))
              socket))
    ;; Authenticate if credentials are set
    (when (and (wire-client-auth-id client) (wire-client-auth-secret client))
      (let ((response (client-send client :auth
                                   (list :id (wire-client-auth-id client)
                                         :secret (wire-client-auth-secret client)))))
        (declare (ignore response))))
    client))

(defun client-disconnect (client)
  "Disconnect CLIENT from its server."
  (when (wire-client-socket client)
    (close (wire-client-socket client))
    (setf (wire-client-socket client) nil))
  client)

(defun client-connected-p (client)
  "Return T if CLIENT has an open socket."
  (and (wire-client-socket client) (open-stream-p (wire-client-socket client))))

(defun client-send (client op &optional data)
  "Send a request to the server and return the response.
OP is the operation keyword, DATA is the optional payload."
  (let ((stream (wire-client-socket client)))
    (unless stream
      (error "Client is not connected."))
    (let ((request (list :op op :data data)))
      (write-sequence (encode-message request) stream)
      (finish-output stream)
      (let ((response (decode-message stream)))
        (unless response
          (error "Server closed connection."))
        (unless (getf response :ok)
          (error "Server error: ~A" (getf response :error)))
        (getf response :data)))))

;; ── Convenience client operations ──

(defun client-ping (client)
  "Send a ping to the server.  Returns :PONG on success."
  (client-send client :ping))

(defun client-transact (client datoms)
  "Submit DATOMS (a list of DATOMs) as a transaction.  Returns the new
basis tx-id."
  (client-send client :transact
               (mapcar #'kairos/datom:encode-datom datoms)))

(defun client-query (client query-form)
  "Execute QUERY-FORM (a Datalog query s-expression) on the server.
Returns a list of result rows."
  (client-send client :query query-form))

(defun client-sync (client)
  "Get the current basis tx-id from the server."
  (client-send client :sync))

(defun client-entity (client eid)
  "Look up entity EID on the server.  Returns a list of datoms."
  (let ((encoded (client-send client :entity eid)))
    (mapcar #'kairos/datom:decode-datom encoded)))

(defun client-db-as-of (client tx-id)
  "Get a basis pinned to TX-ID from the server."
  (client-send client :db-as-of tx-id))

(defun client-db-since (client tx-id)
  "Get a basis since TX-ID from the server."
  (client-send client :db-since tx-id))

(setf (documentation 'wire-server-running-p 'function)
      "Return T if WIRE-SERVER is currently accepting connections.")
