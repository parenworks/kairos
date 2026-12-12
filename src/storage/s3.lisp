;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; Optional S3 transport. Delegate signing, retries and pagination to AWS CLI v2.

(in-package #:kairos/storage/block)

(defclass s3-block-store (block-store)
  ((bucket :reader s3-bucket :initarg :bucket)
   (prefix :reader s3-prefix :initarg :prefix)
   (endpoint :reader s3-endpoint :initarg :endpoint)
   (runner :reader s3-runner :initarg :runner)))

(defun aws-cli (args)
  (uiop:run-program args :output :string :error-output :string :ignore-error-status t))

(defun make-s3-block-store (bucket &key (prefix "kairos/") endpoint (runner #'aws-cli))
  "Use an existing BUCKET via AWS CLI v2. ENDPOINT selects an S3-compatible
service. Use separate prefixes for distinct encryption keys."
  (unless (and (plusp (length bucket)) (not (char= #\- (char bucket 0)))
               (cl-ppcre:scan "^[A-Za-z0-9_./-]*$" prefix)
               (or (zerop (length prefix)) (char= #\/ (char prefix (1- (length prefix))))))
    (error "Invalid bucket or prefix. Nonempty prefixes must end in a slash."))
  (make-instance 's3-block-store :bucket bucket :prefix prefix :endpoint endpoint :runner runner))

(defun s3-command (store operation id &rest options)
  (let ((args (append (list "aws" "--no-cli-pager")
                      (when (s3-endpoint store) (list "--endpoint-url" (s3-endpoint store)))
                      (list "s3api" operation "--bucket" (s3-bucket store))
                      (when id (list "--key" (concatenate 'string (s3-prefix store)
                                                         (block-id-string id))))
                      options)))
    (multiple-value-bind (out err code) (funcall (s3-runner store) args)
      (cond ((zerop code) out)
            ((and (member operation '("head-object" "get-object") :test #'equal)
                  (or (search "(404)" err) (search "(NoSuchKey)" err))) nil)
            ((and (equal operation "put-object") (search "(PreconditionFailed)" err)) t)
            (t (error "S3 ~A failed (~D): ~A" operation code err))))))

(defmethod block-store-get ((store s3-block-store) id)
  (uiop:with-temporary-file (:pathname path)
    (when (s3-command store "get-object" id (namestring path))
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
          (unless (= (length bytes) (read-sequence bytes in)) (error "Incomplete S3 download."))
          bytes)))))

(defmethod block-store-put-with-id ((store s3-block-store) id data)
  (uiop:with-temporary-file (:pathname path :stream out :element-type '(unsigned-byte 8))
    (write-sequence data out)
    :close-stream
    (s3-command store "put-object" id "--if-none-match" "*" "--body" (namestring path)))
  id)

(defmethod block-store-put ((store s3-block-store) data)
  (block-store-put-with-id store (make-block-id data) data))

(defmethod block-store-exists-p ((store s3-block-store) id)
  (not (null (s3-command store "head-object" id))))

(defmethod block-store-list ((store s3-block-store) &optional (prefix ""))
  (let* ((root (s3-prefix store))
         (filter (concatenate 'string root (or prefix "")))
         (text (s3-command store "list-objects-v2" nil "--prefix" filter
                           "--query" "Contents[].Key" "--output" "text")))
    (loop for key in (uiop:split-string text :separator '(#\Tab #\Return #\Newline))
          when (and (uiop:string-prefix-p filter key) (= (length key) (+ 64 (length root)))
                    (every (lambda (c) (digit-char-p c 16)) (subseq key (length root))))
            collect (make-block-id% (ironclad:hex-string-to-byte-array (subseq key (length root)))))))

(defmethod block-store-delete ((store s3-block-store) id)
  (s3-command store "delete-object" id)
  t)
