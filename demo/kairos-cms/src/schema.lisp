;;;; demo/kairos-cms/src/schema.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; CMS schema definition.  Shows how to define attributes with
;;;; various types, cardinalities, and uniqueness constraints.

(in-package #:kairos-cms/schema)

(defun make-cms-schema ()
  "Create the CMS schema with all required attributes."
  (kairos/schema:make-schema
   ;; User attributes
   (make-instance 'kairos/schema:attribute
                  :name :user/username :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :unique :identity
                  :doc "Unique username for login")
   (make-instance 'kairos/schema:attribute
                  :name :user/email :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :unique :identity
                  :doc "User email address")
   (make-instance 'kairos/schema:attribute
                  :name :user/display-name :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :doc "Display name shown on posts and comments")
   (make-instance 'kairos/schema:attribute
                  :name :user/bio :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :doc "User biography")
   (make-instance 'kairos/schema:attribute
                  :name :user/avatar-hash :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :doc "Content-addressed avatar image hash")

   ;; Post attributes
   (make-instance 'kairos/schema:attribute
                  :name :post/title :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :doc "Post title")
   (make-instance 'kairos/schema:attribute
                  :name :post/slug :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :unique :identity
                  :doc "URL-friendly post identifier")
   (make-instance 'kairos/schema:attribute
                  :name :post/body :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :doc "Post body content (markdown)")
   (make-instance 'kairos/schema:attribute
                  :name :post/author :type kairos/schema:+type-ref+
                  :cardinality kairos/schema:+card-one+
                  :doc "Reference to user entity who authored the post")
   (make-instance 'kairos/schema:attribute
                  :name :post/published :type kairos/schema:+type-boolean+
                  :cardinality kairos/schema:+card-one+
                  :doc "Whether the post is published")
   (make-instance 'kairos/schema:attribute
                  :name :post/created-at :type kairos/schema:+type-integer+
                  :cardinality kairos/schema:+card-one+
                  :doc "Post creation timestamp (Unix epoch seconds)")
   (make-instance 'kairos/schema:attribute
                  :name :post/updated-at :type kairos/schema:+type-integer+
                  :cardinality kairos/schema:+card-one+
                  :doc "Post last update timestamp")
   (make-instance 'kairos/schema:attribute
                  :name :post/cover-hash :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :doc "Content-addressed cover image hash")

   ;; Tag attributes
   (make-instance 'kairos/schema:attribute
                  :name :tag/name :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :unique :identity
                  :doc "Tag name")
   (make-instance 'kairos/schema:attribute
                  :name :tag/color :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :doc "Tag display color (hex)")

   ;; Post-tag relationship (many-to-many via refs)
   (make-instance 'kairos/schema:attribute
                  :name :post/tag :type kairos/schema:+type-ref+
                  :cardinality kairos/schema:+card-many+
                  :doc "Tags associated with a post")

   ;; Comment attributes
   (make-instance 'kairos/schema:attribute
                  :name :comment/body :type kairos/schema:+type-string+
                  :cardinality kairos/schema:+card-one+
                  :doc "Comment body text")
   (make-instance 'kairos/schema:attribute
                  :name :comment/author :type kairos/schema:+type-ref+
                  :cardinality kairos/schema:+card-one+
                  :doc "Reference to user who wrote the comment")
   (make-instance 'kairos/schema:attribute
                  :name :comment/post :type kairos/schema:+type-ref+
                  :cardinality kairos/schema:+card-one+
                  :doc "Reference to post the comment is on")
   (make-instance 'kairos/schema:attribute
                  :name :comment/created-at :type kairos/schema:+type-integer+
                  :cardinality kairos/schema:+card-one+
                  :doc "Comment creation timestamp")))

(defun ensure-schema (transactor)
  "Ensure the transactor has the CMS schema registered."
  (let ((schema (kairos/transactor:transactor-schema transactor)))
    (dolist (attr (kairos/schema:schema-attributes
                   (make-cms-schema)))
      (unless (kairos/schema:schema-attribute schema (kairos/schema:attribute-name attr))
        (kairos/schema:register-attribute schema attr)))))
