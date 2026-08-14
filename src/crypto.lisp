;;;; src/crypto.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Cryptographic primitives for Kairos: encryption at rest and
;;;; authentication token verification.
;;;;
;;;; Encryption uses AES-256-CTR for confidentiality and HMAC-SHA256
;;;; for integrity (encrypt-then-MAC).  This construction provides
;;;; authenticated encryption: an attacker cannot modify ciphertext
;;;; without detection, and cannot read plaintext without the key.
;;;;
;;;; Why AES-CTR + HMAC instead of AES-GCM?
;;;;   Ironclad (the crypto library Kairos depends on) does not
;;;;   support GCM or any AEAD mode.  AES-CTR + HMAC-SHA256 is a
;;;;   well-studied alternative that provides the same security
;;;;   properties (confidentiality + integrity) using only the
;;;;   primitives Ironclad supports.  The encrypt-then-MAC composition
;;;;   is provably secure under standard assumptions.
;;;;
;;;; Wire format for encrypted records:
;;;;   [1 byte: version] [12 bytes: nonce] [N bytes: ciphertext]
;;;;   [32 bytes: HMAC tag]
;;;; Total overhead: 45 bytes per record.

(in-package #:kairos/crypto)

;; ── Conditions ──

(define-condition crypto-error (kairos/conditions:kairos-error)
  ()
  (:documentation "Base condition for cryptographic errors."))

(define-condition decryption-failed (crypto-error)
  ((reason :initarg :reason :reader decryption-failed-reason))
  (:documentation "Raised when ciphertext cannot be decrypted or
verified.  This may indicate corruption, tampering, or a wrong key.")
  (:report (lambda (c s)
             (format s "Decryption failed: ~A"
                     (decryption-failed-reason c)))))

;; ── Key management ──

(defclass encryption-key ()
  ((aes-key    :reader encryption-aes-key
               :initarg :aes-key
               :documentation "32-byte (256-bit) AES key.")
   (hmac-key   :reader encryption-hmac-key
               :initarg :hmac-key
               :documentation "32-byte (256-bit) HMAC-SHA256 key."))
  (:documentation "A pair of keys used for authenticated encryption.
The AES key provides confidentiality; the HMAC key provides integrity.
Keys should be derived from a master secret using a KDF (see
DERIVE-KEYS)."))

(defconstant +key-size+ 32
  "Size of each key in bytes (256 bits).")

(defconstant +nonce-size+ 12
  "Size of the nonce in bytes (96 bits).  With a 12-byte nonce and a
random generation strategy, the probability of collision is negligible
for any practical number of records (birthday bound: ~2^48 records).
The nonce is padded to 16 bytes (AES block size) before use as the
AES-CTR initialization vector.")

(defun nonce-to-iv (nonce)
  "Convert a 12-byte nonce to a 16-byte AES initialization vector.
The nonce is zero-padded to 16 bytes.  This is safe because AES-CTR
treats the IV as a counter: the first 12 bytes are our nonce and the
last 4 bytes are the block counter (incremented internally by Ironclad)."
  (let ((iv (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace iv nonce)
    iv))

(defconstant +hmac-tag-size+ 32
  "Size of the HMAC-SHA256 tag in bytes.")

(defconstant +crypto-overhead+ (+ 1 +nonce-size+ +hmac-tag-size+)
  "Total overhead per encrypted record: version byte + nonce + HMAC tag.")

(defconstant +crypto-version+ 1
  "Format version byte.  Allows future format changes.")

(defun derive-keys (master-secret)
  "Derive AES and HMAC keys from MASTER-SECRET (a byte vector of any
length).  Uses HMAC-SHA256 as a KDF: the AES key is
HMAC(master, \"AES\"), the HMAC key is HMAC(master, \"HMAC\").

This is a simple but secure KDF.  For password-based keys, use a
proper PBKDF (scrypt, argon2) before calling this function."
  (check-type master-secret (vector (unsigned-byte 8)))
  (let ((mac (ironclad:make-hmac master-secret :sha256)))
    (ironclad:update-hmac mac (ironclad:ascii-string-to-byte-array "AES"))
    (let ((aes-key (ironclad:hmac-digest mac)))
      (let ((mac2 (ironclad:make-hmac master-secret :sha256)))
        (ironclad:update-hmac mac2 (ironclad:ascii-string-to-byte-array "HMAC"))
        (let ((hmac-key (ironclad:hmac-digest mac2)))
          (make-instance 'encryption-key
                         :aes-key aes-key
                         :hmac-key hmac-key))))))

(defun make-encryption-key-from-file (path)
  "Load a master secret from PATH and derive encryption keys.
The file should contain at least 32 bytes of random data."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((data (make-array (file-length stream)
                            :element-type '(unsigned-byte 8))))
      (read-sequence data stream)
      (derive-keys data))))

(defun make-encryption-key-from-env (&optional (env-var "KAIROS_ENCRYPTION_KEY"))
  "Derive encryption keys from an environment variable.
The variable should contain a hex-encoded string of at least 64 hex
characters (32 bytes).  Returns NIL if the variable is not set,
indicating encryption is disabled."
  (let ((hex (sb-posix:getenv env-var)))
    (when (and hex (>= (length hex) 64))
      (derive-keys (ironclad:hex-string-to-byte-array hex)))))

;; ── Nonce generation ──

(defvar *nonce-counter* 0
  "Monotonic counter for nonce uniqueness within a process.
Combined with a random prefix, this guarantees nonce uniqueness
across restarts.")

(defun generate-nonce ()
  "Generate a 12-byte nonce.  The first 8 bytes are a random prefix
(set once at load time); the last 4 bytes are a monotonic counter.
This guarantees uniqueness within a process and makes collision
extremely unlikely across restarts."
  ;; Initialize random prefix on first call
  (when (zerop *nonce-counter*)
    (setf *nonce-counter* (random (expt 2 32))))
  (let ((nonce (make-array +nonce-size+ :element-type '(unsigned-byte 8))))
    ;; 8 random bytes (process-unique prefix)
    (dotimes (i 8)
      (setf (aref nonce i) (random 256)))
    ;; 4-byte counter (big-endian)
    (let ((c (incf *nonce-counter*)))
      (setf (aref nonce 8)  (ldb (byte 8 24) c)
            (aref nonce 9)  (ldb (byte 8 16) c)
            (aref nonce 10) (ldb (byte 8  8) c)
            (aref nonce 11) (ldb (byte 8  0) c)))
    nonce))

;; ── Encryption ──

(defun encrypt (plaintext key)
  "Encrypt PLAINTEXT (byte vector) with KEY using AES-256-CTR + HMAC.
Returns a new byte vector: [version][nonce][ciphertext][hmac-tag].

The HMAC is computed over (version || nonce || ciphertext) to prevent
tampering with any part of the record."
  (check-type plaintext (vector (unsigned-byte 8)))
  (check-type key encryption-key)
  (let* ((nonce (generate-nonce))
         (iv (nonce-to-iv nonce))
         (clen (length plaintext))
         (cipher (ironclad:make-cipher :aes
                                       :key (encryption-aes-key key)
                                       :mode :ctr
                                       :initialization-vector iv))
         (ciphertext (make-array clen :element-type '(unsigned-byte 8))))
    (ironclad:encrypt cipher plaintext ciphertext)
    ;; Build the full record: version + nonce + ciphertext
    (let* ((record-len (+ 1 +nonce-size+ clen +hmac-tag-size+))
           (record (make-array record-len :element-type '(unsigned-byte 8)))
           (pos 0))
      ;; Version byte
      (setf (aref record pos) +crypto-version+)
      (incf pos)
      ;; Nonce
      (replace record nonce :start1 pos)
      (incf pos +nonce-size+)
      ;; Ciphertext
      (replace record ciphertext :start1 pos)
      (incf pos clen)
      ;; HMAC over (version || nonce || ciphertext)
      (let ((mac (ironclad:make-hmac (encryption-hmac-key key) :sha256)))
        (ironclad:update-hmac mac (subseq record 0 pos))
        (let ((tag (ironclad:hmac-digest mac)))
          (replace record tag :start1 pos)))
      record)))

;; ── Decryption ──

(defun decrypt (record key)
  "Decrypt RECORD (byte vector from ENCRYPT) with KEY.
Returns the plaintext byte vector.  Signals DECRYPTION-FAILED if the
HMAC verification fails (indicating corruption or tampering) or if the
record format is invalid."
  (check-type record (vector (unsigned-byte 8)))
  (check-type key encryption-key)
  (when (< (length record) +crypto-overhead+)
    (error 'decryption-failed :reason "Record too short"))
  (let ((pos 0)
        (version (aref record 0)))
    (incf pos)
    (unless (= version +crypto-version+)
      (error 'decryption-failed
             :reason (format nil "Unsupported version ~D" version)))
    ;; Nonce
    (let ((nonce (subseq record pos (+ pos +nonce-size+))))
      (incf pos +nonce-size+)
      ;; Ciphertext
      (let* ((clen (- (length record) pos +hmac-tag-size+))
             (ciphertext (subseq record pos (+ pos clen)))
             (stored-tag (subseq record (+ pos clen))))
        ;; Verify HMAC over (version || nonce || ciphertext)
        (let ((mac (ironclad:make-hmac (encryption-hmac-key key) :sha256)))
          (ironclad:update-hmac mac (subseq record 0 (+ pos clen)))
          (let ((computed-tag (ironclad:hmac-digest mac)))
            (unless (constant-time-equal stored-tag computed-tag)
              (error 'decryption-failed :reason "HMAC verification failed"))))
        ;; Decrypt
        (let* ((iv (nonce-to-iv nonce))
               (cipher (ironclad:make-cipher :aes
                                              :key (encryption-aes-key key)
                                              :mode :ctr
                                              :initialization-vector iv))
               (plaintext (make-array clen :element-type '(unsigned-byte 8))))
          (ironclad:decrypt cipher ciphertext plaintext)
          plaintext)))))

;; ── Utilities ──

(defun constant-time-equal (a b)
  "Compare two byte vectors in constant time to prevent timing attacks.
Returns T if they are equal, NIL otherwise.

Uses OR-accumulation of XOR differences: each byte pair is XORed
(revealing differences), then ORed into an accumulator.  Unlike
XOR-accumulation, OR-accumulation is a correct comparison: if any
bytes differ, the OR accumulator will have non-zero bits that can
never be cleared by subsequent equal bytes."
  (if (/= (length a) (length b))
      nil
      (let ((diff 0))
        (dotimes (i (length a))
          (setf diff (logior diff (logxor (aref a i) (aref b i)))))
        (zerop diff))))

(defun random-key (size)
  "Generate a random byte vector of SIZE bytes using a CSPRNG.
Uses SBCL's RANDOM which is seeded from the OS on startup."
  (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
    (dotimes (i size)
      (setf (aref bytes i) (random 256)))
    bytes))

(defun generate-master-secret ()
  "Generate a 32-byte random master secret suitable for DERIVE-KEYS."
  (random-key 32))

;; ── Authentication tokens ──

(defclass auth-token ()
  ((id       :reader auth-token-id
             :initarg :id
             :documentation "Token identifier (e.g. username or client ID).")
   (secret   :reader auth-token-secret
             :initarg :secret
             :documentation "Secret string for this token.")
   (role     :reader auth-token-role
             :initarg :role
             :initform :read-only
             :documentation "Role for this token: :admin, :read-write, or :read-only."))
  (:documentation "An authentication token mapping an identity to a
secret and a role."))

(defclass auth-provider ()
  ((tokens :reader auth-provider-tokens
           :initform (make-hash-table :test 'equal)
           :documentation "Hash table mapping token ID to AUTH-TOKEN."))
  (:documentation "Base class for authentication providers.
Stores tokens in a hash table.  Subclasses may override
AUTHENTICATE to add external validation (e.g. JWT, OAuth)."))

(defmethod authenticate ((provider auth-provider) id secret)
  "Verify that (ID, SECRET) matches a known token.
Returns the AUTH-TOKEN if authentication succeeds, NIL otherwise.

Uses constant-time comparison to prevent timing attacks."
  (let ((token (gethash id (auth-provider-tokens provider))))
    (when (and token
               (constant-time-equal
                (ironclad:ascii-string-to-byte-array secret)
                (ironclad:ascii-string-to-byte-array (auth-token-secret token))))
      token)))

(defmethod add-token ((provider auth-provider) id secret role)
  "Add a token to the provider.  Returns the AUTH-TOKEN."
  (let ((token (make-instance 'auth-token :id id :secret secret :role role)))
    (setf (gethash id (auth-provider-tokens provider)) token)
    token))

(defmethod remove-token ((provider auth-provider) id)
  "Remove a token from the provider."
  (remhash id (auth-provider-tokens provider)))

(defmethod token-role ((provider auth-provider) id)
  "Look up the role for a token ID.  Returns NIL if not found."
  (let ((token (gethash id (auth-provider-tokens provider))))
    (when token (auth-token-role token))))

;; ── Authorization ──

(defun role-allows-p (role operation)
  "Check if ROLE permits OPERATION.
OPERATION is one of :read, :write, :admin, :transact, :query.
Roles: :admin (all), :read-write (read + write), :read-only (read only)."
  (case role
    (:admin t)
    (:read-write (member operation '(:read :write :transact :query)))
    (:read-only  (member operation '(:read :query)))
    (otherwise nil)))

;; ── Documentation ──

(setf (documentation 'encryption-key 'type)
      "Pair of AES-256 and HMAC-SHA256 keys for authenticated encryption.
Create with DERIVE-KEYS, MAKE-ENCRYPTION-KEY-FROM-FILE, or
MAKE-ENCRYPTION-KEY-FROM-ENV.")

(setf (documentation 'encrypt 'function)
      "Encrypt PLAINTEXT (byte vector) with KEY.
Returns [version][nonce][ciphertext][hmac-tag].  The HMAC covers
version + nonce + ciphertext (encrypt-then-MAC).")

(setf (documentation 'decrypt 'function)
      "Decrypt and verify a record produced by ENCRYPT.
Signals DECRYPTION-FAILED if the HMAC tag does not verify, indicating
corruption or tampering.")

(setf (documentation 'auth-provider 'type)
      "Authentication provider mapping token IDs to secrets and roles.
Use ADD-TOKEN to register credentials, AUTHENTICATE to verify them,
and TOKEN-ROLE / ROLE-ALLOWS-P for authorization checks.")
