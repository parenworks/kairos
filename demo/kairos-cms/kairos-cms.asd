;;;; demo/kairos-cms/kairos-cms.asd
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; ASDF system definition for the Kairos CMS demo.

(asdf:defsystem #:kairos-cms
  :description "CMS demo application showcasing Kairos database capabilities"
  :author "Glenn"
  :license "AGPL-3.0-or-later"
  :version "0.0.1"
  :depends-on (#:kairos
               #:clack
               #:cl-who
               #:ironclad
               #:cl-ppcre)
  :components
  ((:module "src"
    :components
    ((:file "packages")
     (:file "org-html"  :depends-on ("packages"))
     (:file "schema"    :depends-on ("packages"))
     (:file "db"        :depends-on ("packages" "schema"))
     (:file "blob-store" :depends-on ("packages" "db"))
     (:file "models"    :depends-on ("packages" "db" "schema"))
     (:file "routes"    :depends-on ("packages" "db" "models" "blob-store" "org-html"))
     (:file "app"       :depends-on ("routes"))
     (:file "server"    :depends-on ("app")))))
  :in-order-to ((test-op (test-op #:kairos-cms/tests))))
