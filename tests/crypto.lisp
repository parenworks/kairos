;;;; tests/crypto.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Tests for the crypto module: encryption, decryption, tampering
;;;; detection, authentication, and authorization.

(in-package #:kairos/tests/crypto)

(def-suite :kairos/crypto
  :description "Crypto module tests."
  :in :kairos)

(in-suite :kairos/crypto)

;; ── Encryption / decryption round-trip ──

(test encrypt-decrypt-roundtrip
  "Encrypt then decrypt returns the original plaintext."
  (let* ((master (kairos/crypto:generate-master-secret))
         (key (kairos/crypto:derive-keys master))
         (plaintext (ironclad:ascii-string-to-byte-array
                     "Secret database contents")))
    (let ((ciphertext (kairos/crypto:encrypt plaintext key)))
      (is (not (equalp plaintext ciphertext)))
      (let ((decrypted (kairos/crypto:decrypt ciphertext key)))
        (is (equalp plaintext decrypted))))))

(test encrypt-produces-different-ciphertexts
  "Encrypting the same plaintext twice produces different ciphertexts
due to random nonces."
  (let* ((master (kairos/crypto:generate-master-secret))
         (key (kairos/crypto:derive-keys master))
         (plaintext (ironclad:ascii-string-to-byte-array "Same data")))
    (let ((ct1 (kairos/crypto:encrypt plaintext key))
          (ct2 (kairos/crypto:encrypt plaintext key)))
      (is (not (equalp ct1 ct2))))))

(test encrypt-empty-plaintext
  "Encrypting an empty byte vector works."
  (let* ((master (kairos/crypto:generate-master-secret))
         (key (kairos/crypto:derive-keys master))
         (plaintext (make-array 0 :element-type '(unsigned-byte 8))))
    (let ((ciphertext (kairos/crypto:encrypt plaintext key)))
      (let ((decrypted (kairos/crypto:decrypt ciphertext key)))
        (is (equalp plaintext decrypted))))))

(test encrypt-large-plaintext
  "Encrypting a large (64KB) plaintext works."
  (let* ((master (kairos/crypto:generate-master-secret))
         (key (kairos/crypto:derive-keys master))
         (plaintext (make-array 65536 :element-type '(unsigned-byte 8))))
    (dotimes (i 65536)
      (setf (aref plaintext i) (random 256)))
    (let ((ciphertext (kairos/crypto:encrypt plaintext key)))
      (let ((decrypted (kairos/crypto:decrypt ciphertext key)))
        (is (equalp plaintext decrypted))))))

;; ── Tampering detection ──

(test tampering-detected
  "Modifying a single byte of ciphertext causes decryption to fail."
  (let* ((master (kairos/crypto:generate-master-secret))
         (key (kairos/crypto:derive-keys master))
         (plaintext (ironclad:ascii-string-to-byte-array "Important data"))
         (ciphertext (kairos/crypto:encrypt plaintext key)))
    (let ((tampered (copy-seq ciphertext)))
      ;; Flip a bit in the ciphertext (not the HMAC tag)
      (setf (aref tampered 20) (logxor (aref tampered 20) 1))
      (signals kairos/crypto:decryption-failed
        (kairos/crypto:decrypt tampered key)))))

(test hmac-tampering-detected
  "Modifying the HMAC tag causes decryption to fail."
  (let* ((master (kairos/crypto:generate-master-secret))
         (key (kairos/crypto:derive-keys master))
         (plaintext (ironclad:ascii-string-to-byte-array "Important data"))
         (ciphertext (kairos/crypto:encrypt plaintext key)))
    (let ((tampered (copy-seq ciphertext)))
      ;; Flip a bit in the last byte (HMAC tag)
      (setf (aref tampered (1- (length tampered)))
            (logxor (aref tampered (1- (length tampered))) 1))
      (signals kairos/crypto:decryption-failed
        (kairos/crypto:decrypt tampered key)))))

(test wrong-key-fails
  "Decrypting with a different key fails."
  (let* ((key1 (kairos/crypto:derive-keys (kairos/crypto:generate-master-secret)))
         (key2 (kairos/crypto:derive-keys (kairos/crypto:generate-master-secret)))
         (plaintext (ironclad:ascii-string-to-byte-array "Secret"))
         (ciphertext (kairos/crypto:encrypt plaintext key1)))
    (signals kairos/crypto:decryption-failed
      (kairos/crypto:decrypt ciphertext key2))))

(test truncated-record-fails
  "A record shorter than the crypto overhead fails to decrypt."
  (let* ((master (kairos/crypto:generate-master-secret))
         (key (kairos/crypto:derive-keys master))
         (short (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)))
    (signals kairos/crypto:decryption-failed
      (kairos/crypto:decrypt short key))))

;; ── Key derivation ──

(test derive-keys-produces-different-keys
  "Deriving keys from different master secrets produces different keys."
  (let ((key1 (kairos/crypto:derive-keys (kairos/crypto:generate-master-secret)))
        (key2 (kairos/crypto:derive-keys (kairos/crypto:generate-master-secret))))
    (is (not (equalp (kairos/crypto:encryption-aes-key key1)
                     (kairos/crypto:encryption-aes-key key2))))))

(test derive-keys-deterministic
  "Deriving keys from the same master secret produces the same keys."
  (let* ((master (kairos/crypto:generate-master-secret))
         (key1 (kairos/crypto:derive-keys master))
         (key2 (kairos/crypto:derive-keys master)))
    (is (equalp (kairos/crypto:encryption-aes-key key1)
                (kairos/crypto:encryption-aes-key key2)))
    (is (equalp (kairos/crypto:encryption-hmac-key key1)
                (kairos/crypto:encryption-hmac-key key2)))))

;; ── Constant-time comparison ──

(test constant-time-equal-same
  "Constant-time comparison returns T for equal vectors."
  (let ((a (ironclad:ascii-string-to-byte-array "hello"))
        (b (ironclad:ascii-string-to-byte-array "hello")))
    (is (kairos/crypto:constant-time-equal a b))))

(test constant-time-equal-different
  "Constant-time comparison returns NIL for different vectors."
  (let ((a (ironclad:ascii-string-to-byte-array "hello"))
        (b (ironclad:ascii-string-to-byte-array "world")))
    (is (not (kairos/crypto:constant-time-equal a b)))))

(test constant-time-equal-different-length
  "Constant-time comparison returns NIL for different-length vectors."
  (let ((a (ironclad:ascii-string-to-byte-array "hello"))
        (b (ironclad:ascii-string-to-byte-array "hi")))
    (is (not (kairos/crypto:constant-time-equal a b)))))

;; ── Authentication ──

(test auth-valid-credentials
  "Valid credentials authenticate successfully."
  (let ((provider (make-instance 'kairos/crypto:auth-provider)))
    (kairos/crypto:add-token provider "alice" "secret123" :admin)
    (let ((token (kairos/crypto:authenticate provider "alice" "secret123")))
      (is-true token)
      (is (eq (kairos/crypto:auth-token-role token) :admin)))))

(test auth-invalid-credentials
  "Invalid credentials are rejected."
  (let ((provider (make-instance 'kairos/crypto:auth-provider)))
    (kairos/crypto:add-token provider "alice" "secret123" :admin)
    (is (not (kairos/crypto:authenticate provider "alice" "wrong")))
    (is (not (kairos/crypto:authenticate provider "bob" "secret123")))))

(test auth-unknown-user
  "Unknown user is rejected."
  (let ((provider (make-instance 'kairos/crypto:auth-provider)))
    (is (not (kairos/crypto:authenticate provider "nobody" "password")))))

(test auth-remove-token
  "Removed tokens can no longer authenticate."
  (let ((provider (make-instance 'kairos/crypto:auth-provider)))
    (kairos/crypto:add-token provider "alice" "secret" :admin)
    (is (kairos/crypto:authenticate provider "alice" "secret"))
    (kairos/crypto:remove-token provider "alice")
    (is (not (kairos/crypto:authenticate provider "alice" "secret")))))

;; ── Authorization ──

(test role-admin-allows-all
  "Admin role allows all operations."
  (dolist (op '(:read :write :admin :transact :query))
    (is (kairos/crypto:role-allows-p :admin op))))

(test role-read-write-allows-read-and-write
  "Read-write role allows read and write but not admin."
  (is (kairos/crypto:role-allows-p :read-write :read))
  (is (kairos/crypto:role-allows-p :read-write :write))
  (is (kairos/crypto:role-allows-p :read-write :transact))
  (is (kairos/crypto:role-allows-p :read-write :query))
  (is (not (kairos/crypto:role-allows-p :read-write :admin))))

(test role-read-only-allows-read-only
  "Read-only role allows read but not write."
  (is (kairos/crypto:role-allows-p :read-only :read))
  (is (kairos/crypto:role-allows-p :read-only :query))
  (is (not (kairos/crypto:role-allows-p :read-only :write)))
  (is (not (kairos/crypto:role-allows-p :read-only :transact)))
  (is (not (kairos/crypto:role-allows-p :read-only :admin))))

(test role-unknown-allows-nothing
  "Unknown role allows nothing."
  (is (not (kairos/crypto:role-allows-p :unknown :read)))
  (is (not (kairos/crypto:role-allows-p nil :read))))
