;;;; demo/kairos-cms/src/app.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; CMS application initialization and seed data.

(in-package #:kairos-cms)

(defvar *cms-port* 5000
  "Port for the CMS web server.")

(defvar *cms-data-dir* "/tmp/kairos-cms"
  "Directory for CMS database files.")

(defvar *clack-handler* nil
  "The Clack handler instance.")

(defun seed-data ()
  "Populate the CMS with sample data for demonstration."
  ;; Create users
  (let ((alice (kairos-cms/models:create-user
                "alice" "alice@example.com" "Alice Anderson"
                :bio "Writer and database enthusiast."))
        (bob (kairos-cms/models:create-user
              "bob" "bob@example.com" "Bob Brown"
              :bio "Lisp hacker since 1985.")))
    ;; Create posts
    (let ((p1 (kairos-cms/models:create-post
               "Welcome to Kairos CMS"
               "This is a demo content management system built on Kairos, an immutable temporal database for Common Lisp.

Kairos stores all data as EAV tuples (entity, attribute, value) and supports:
- Datalog queries with joins and recursion
- Time travel: query the database as-of any past transaction
- Content-addressed binary storage for images
- Schema migrations for evolving data models

This post was created as seed data. Try editing it and then viewing the history page to see time travel in action!"
               alice :published t))
          (p2 (kairos-cms/models:create-post
               "Why Datalog is Better Than SQL for EAV"
               "When data is stored as entity-attribute-value triples, SQL queries become awkward. You need multiple joins just to express simple relationships.

Datalog, on the other hand, was designed for relational logic. A query like 'find all posts by Alice' becomes:

  (q :select (?title)
      :where ((?p :post/title ?title)
              (?p :post/author ?alice)))

No joins to write - the engine handles unification automatically. And recursive rules (like finding all descendants in a hierarchy) are first-class, not bolted-on CTEs."
               bob :published t))
          (p3 (kairos-cms/models:create-post
               "Time Travel Made Simple"
               "Every transaction in Kairos is recorded with a transaction ID. You can query the database as it existed at any point in time:

  (db-as-of (db) 5)  ; See the database at transaction 5

This is possible because data is never mutated - only asserted or retracted. The full history is always available without any extra storage overhead.

Try it: edit this post, then visit the History page to see every change."
               alice :published t)))
      ;; Create tags
      (let ((tag-lisp (kairos-cms/models:create-tag "lisp" :color "#9b59b6"))
            (tag-db (kairos-cms/models:create-tag "database" :color "#e74c3c"))
            (tag-demo (kairos-cms/models:create-tag "demo" :color "#27ae60")))
        ;; Tag the posts
        (kairos-cms/models:add-tag-to-post p1 tag-demo)
        (kairos-cms/models:add-tag-to-post p1 tag-lisp)
        (kairos-cms/models:add-tag-to-post p2 tag-db)
        (kairos-cms/models:add-tag-to-post p2 tag-lisp)
        (kairos-cms/models:add-tag-to-post p3 tag-db)
        (kairos-cms/models:add-tag-to-post p3 tag-demo))
      ;; Create comments
      (kairos-cms/models:create-comment
       p1 bob "Great intro! Looking forward to more posts.")
      (kairos-cms/models:create-comment
       p1 alice "Thanks! I'll be writing more soon.")
      ;; Edit a post to demonstrate time travel
      (kairos-cms/models:update-post
       p1 :body "This is a demo content management system built on Kairos, an immutable temporal database for Common Lisp.

Kairos stores all data as EAV tuples (entity, attribute, value) and supports:
- Datalog queries with joins and recursion
- Time travel: query the database as-of any past transaction
- Content-addressed binary storage for images
- Schema migrations for evolving data models
- Aggregates: count, sum, min, max, avg with group-by
- Streaming query results for large datasets

This post was created as seed data and then edited. Visit the History page to see both versions!

Updated: This text was added by an edit to demonstrate time travel."))))

(defun start-server (&key (port *cms-port*) (data-dir *cms-data-dir*)
                         (seed nil) (memory nil))
  "Start the CMS web server.
PORT is the HTTP port (default 5000).
DATA-DIR is where database files are stored (default /tmp/kairos-cms).
If SEED is T, populate with sample data.
If MEMORY is T, use in-memory storage instead of files."
  ;; Initialize database
  (if memory
      (kairos-cms/db:init-memory-db)
      (kairos-cms/db:init-db :data-dir data-dir))
  ;; Seed data if requested
  (when seed
    (seed-data))
  ;; Start Clack
  (setf *clack-handler*
        (clack:clackup 'kairos-cms/routes:cms-app
                       :port port
                       :use-thread t
                       :debug nil))
  (format t "~&Kairos CMS running at http://localhost:~A~%" port)
  (format t "~&Data directory: ~A~%" (or data-dir "(in-memory)"))
  *clack-handler*)

(defun stop-server ()
  "Stop the CMS web server."
  (when *clack-handler*
    (clack:stop *clack-handler*)
    (setf *clack-handler* nil)
    (format t "~&Kairos CMS stopped.~%")))
