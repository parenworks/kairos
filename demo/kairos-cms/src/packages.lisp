;;;; demo/kairos-cms/src/packages.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:kairos-cms
  (:use #:cl)
  (:export #:start-server
           #:stop-server
           #:*cms-port*
           #:*cms-data-dir*)
  (:documentation "Kairos CMS - a demo content management system built on Kairos."))

(defpackage #:kairos-cms/schema
  (:use #:cl)
  (:export #:make-cms-schema
           #:ensure-schema)
  (:documentation "CMS schema definitions."))

(defpackage #:kairos-cms/db
  (:use #:cl)
  (:export #:*transactor*
           #:*block-store*
           #:init-db
           #:init-memory-db
           #:get-db
           #:transact)
  (:documentation "Database initialization and access."))

(defpackage #:kairos-cms/blob-store
  (:use #:cl)
  (:export #:store-image
           #:get-image
           #:get-image-mime-type
           #:image-path)
  (:documentation "Binary file storage for CMS images."))

(defpackage #:kairos-cms/models
  (:use #:cl)
  (:export #:create-post
           #:get-post
           #:all-posts
           #:update-post
           #:delete-post
           #:create-user
           #:get-user
           #:all-users
           #:create-comment
           #:post-comments
           #:create-tag
           #:post-tags
           #:add-tag-to-post
           #:posts-by-tag
           #:post-by-slug
           #:post-history
           #:post-revisions
           #:post-word-count
           #:posts-by-author
           #:recent-posts
           #:post-count
           #:posts-with-word-counts)
  (:documentation "CMS data models and queries."))

(defpackage #:kairos-cms/routes
  (:use #:cl #:asdf)
  (:export #:cms-app)
  (:documentation "HTTP routes for the CMS."))

(defpackage #:kairos-cms/org-html
  (:use #:cl)
  (:export #:org-to-html)
  (:documentation "Lightweight Org-mode to HTML converter."))
