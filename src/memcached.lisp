;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; Optional shared cache for immutable content-addressed peer blocks.

(in-package #:kairos/peer)

(defstruct (memcached-cache (:constructor %make-cache)) host port timeout)

(defun make-memcached-cache (&key (host "127.0.0.1") (port 11211) (timeout 0.2))
  "Opt in to plaintext Memcached on a trusted network. Never authoritative."
  (check-type timeout (real (0) *))
  (check-type port (integer 1 65535))
  (%make-cache :host host :port port :timeout timeout))

(defun memcache-line (stream)
  (with-output-to-string (out)
    (loop repeat 256 for byte = (read-byte stream)
          until (= byte 13) do (write-char (code-char byte) out)
          finally (unless (and (= byte 13) (= 10 (read-byte stream)))
                    (error "Malformed cache response.")))))

(defun cache-command (stream command)
  (write-sequence (babel:string-to-octets command :encoding :ascii) stream)
  (write-sequence #(13 10) stream))

(defun read-shared-block (stream key)
  (cache-command stream (format nil "get ~A" key))
  (finish-output stream)
  (let ((line (memcache-line stream)))
    (unless (equal line "END")
      (destructuring-bind (op name flags count) (uiop:split-string line :separator '(#\Space))
        (unless (and (equal op "VALUE") (equal name key) (equal flags "0"))
          (error "Unexpected cache response."))
        (let ((size (parse-integer count)))
          (check-type size (integer 0 1048576))
          (let ((data (make-array size :element-type '(unsigned-byte 8))))
            (unless (and (= size (read-sequence data stream))
                         (equal "" (memcache-line stream))
                         (equal "END" (memcache-line stream)))
              (error "Incomplete cache response."))
            data))))))

(defun shared-block (cache id &optional bytes)
  "A timeout, bad frame, oversized value or wrong digest is a cache miss."
  (when (and cache (<= (length bytes) 1048576))
    (handler-case
        (sb-ext:with-timeout (memcached-cache-timeout cache)
          (let ((socket (iolib:make-socket :connect :active :address-family :ipv4 :type :stream
                                           :remote-host (memcached-cache-host cache)
                                           :remote-port (memcached-cache-port cache)))
                (key (concatenate 'string "kairos:" (kairos/storage/block:block-id-string id))))
            (unwind-protect
                 (if bytes
                     (progn
                       (cache-command socket (format nil "set ~A 0 0 ~D" key (length bytes)))
                       (write-sequence bytes socket)
                       (cache-command socket "")
                       (finish-output socket)
                       (equal "STORED" (memcache-line socket)))
                     (let ((value (read-shared-block socket key)))
                       (and value (kairos/storage/block:verify-block id value) value)))
              (close socket :abort t))))
      (sb-ext:timeout () nil)
      (error () nil))))
