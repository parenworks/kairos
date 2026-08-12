;;;; demo/kairos-cms/src/models.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; CMS data models: posts, users, comments, tags.
;;;; Each model function demonstrates a different Kairos capability:
;;;;   - Basic transact (create, update, delete)
;;;;   - Entity lookup (get-post, get-user)
;;;;   - Datalog queries with joins (all-posts, posts-by-author)
;;;;   - Aggregates (post-count, posts-with-word-counts)
;;;;   - Time travel (post-history, post-revisions)
;;;;   - Many-to-many relationships (tags)

(in-package #:kairos-cms/models)

(defvar *entity-counter* 1000
  "Counter for generating unique entity IDs.")

(defun next-entity-id ()
  "Generate a unique entity ID."
  (incf *entity-counter*))

(defun datom-value (entity attribute)
  "Extract a single value from an entity's datoms."
  (let ((d (find attribute entity :key #'kairos/datom:datom-a :test #'eq)))
    (when d (kairos/datom:datom-v d))))

(defun datom-values (entity attribute)
  "Extract all values for a :card-many attribute from an entity's datoms."
  (mapcar #'kairos/datom:datom-v
          (remove-if-not (lambda (d) (eq (kairos/datom:datom-a d) attribute))
                         entity)))

(defun entity-to-plist (entity &optional attributes)
  "Convert an entity (list of datoms) to a plist.
If ATTRIBUTES is provided, only include those attributes."
  (let ((result nil))
    (dolist (d entity)
      (let ((a (kairos/datom:datom-a d))
            (v (kairos/datom:datom-v d)))
        (when (or (null attributes) (member a attributes))
          (let ((existing (getf result a)))
            (cond
             ((null existing)
              (setf (getf result a) v))
             ((listp existing)
              (setf (getf result a) (append existing (list v))))
             (t
              (setf (getf result a) (list existing v))))))))
    result))

;; ── Users ──

(defun create-user (username email display-name &key bio)
  "Create a new user and return the entity ID."
  (let ((id (next-entity-id)))
    (kairos-cms/db:transact
     (remove nil
             (list (kairos/datom:make-datom id :user/username username)
                   (kairos/datom:make-datom id :user/email email)
                   (kairos/datom:make-datom id :user/display-name display-name)
                   (when bio (kairos/datom:make-datom id :user/bio bio)))))
    id))

(defun get-user (id)
  "Get a user by entity ID.  Returns a plist or NIL."
  (let ((entity (kairos/transactor:view-lookup-entity (kairos-cms/db:get-db) id)))
    (when entity
      (entity-to-plist entity '(:user/username :user/email :user/display-name
                                 :user/bio :user/avatar-hash)))))

(defun all-users ()
  "Return all users via an AEVT index scan."
  (let ((datoms (kairos/transactor:view-lookup-attribute
                 (kairos-cms/db:get-db) :user/username)))
    (mapcar (lambda (d)
              (get-user (kairos/datom:datom-e d)))
            datoms)))

;; ── Posts ──

(defun slugify (title)
  "Convert a title to a URL-friendly slug."
  (string-downcase
   (with-output-to-string (s)
     (loop for c across title
           do (cond ((alphanumericp c) (princ c s))
                    ((char= c #\Space) (princ #\- s))
                    ((char= c #\-) (princ #\- s)))))))

(defun create-post (title body author-id &key (published nil) (cover-hash nil))
  "Create a new blog post and return the entity ID."
  (let ((id (next-entity-id))
        (slug (slugify title))
        (now (get-universal-time)))
    (kairos-cms/db:transact
     (remove nil
             (list (kairos/datom:make-datom id :post/title title)
                   (kairos/datom:make-datom id :post/slug slug)
                   (kairos/datom:make-datom id :post/body body)
                   (kairos/datom:make-datom id :post/author author-id)
                   (kairos/datom:make-datom id :post/published published)
                   (kairos/datom:make-datom id :post/created-at now)
                   (kairos/datom:make-datom id :post/updated-at now)
                   (when cover-hash
                     (kairos/datom:make-datom id :post/cover-hash cover-hash)))))
    id))

(defun get-post (id)
  "Get a post by entity ID.  Returns a plist or NIL."
  (let ((entity (kairos/transactor:view-lookup-entity (kairos-cms/db:get-db) id)))
    (when entity
      (let ((plist (entity-to-plist entity '(:post/title :post/slug :post/body
                                              :post/author :post/published
                                              :post/created-at :post/updated-at
                                              :post/cover-hash))))
        ;; Resolve author reference
        (when (getf plist :post/author)
          (setf (getf plist :post/author-name)
                (datom-value (kairos/transactor:view-lookup-entity
                              (kairos-cms/db:get-db) (getf plist :post/author))
                             :user/display-name)))
        plist))))

(defun post-by-slug (slug)
  "Find a post by its slug using the AVET index."
  (let ((datoms (kairos/transactor:view-lookup-value
                 (kairos-cms/db:get-db) :post/slug slug)))
    (when datoms
      (get-post (kairos/datom:datom-e (first datoms))))))

(defun all-posts (&key (published-only nil))
  "Return all posts, optionally filtered to published only.
Uses a Datalog query to join posts with their authors."
  (let ((results (kairos/query/executor:execute-query
                  (if published-only
                      '(q :select (?id ?title ?slug ?author-name ?created-at)
                          :where ((?id :post/title ?title)
                                  (?id :post/slug ?slug)
                                  (?id :post/author ?author)
                                  (?id :post/published t)
                                  (?id :post/created-at ?created-at)
                                  (?author :user/display-name ?author-name)))
                      '(q :select (?id ?title ?slug ?author-name ?created-at)
                          :where ((?id :post/title ?title)
                                  (?id :post/slug ?slug)
                                  (?id :post/author ?author)
                                  (?id :post/created-at ?created-at)
                                  (?author :user/display-name ?author-name))))
                  :db (kairos-cms/db:get-db))))
    (mapcar (lambda (row)
              (list :id (cdr (assoc '?id row :test #'eq))
                    :title (cdr (assoc '?title row :test #'eq))
                    :slug (cdr (assoc '?slug row :test #'eq))
                    :author (cdr (assoc '?author-name row :test #'eq))
                    :created-at (cdr (assoc '?created-at row :test #'eq))))
            results)))

(defun recent-posts (count)
  "Return the COUNT most recent published posts.
Uses Datalog query with sort and limit."
  (let ((results (kairos/query/executor:execute-query
                  '(q :select (?id ?title ?slug ?author-name ?created-at)
                      :where ((?id :post/title ?title)
                              (?id :post/slug ?slug)
                              (?id :post/author ?author)
                              (?id :post/published t)
                              (?id :post/created-at ?created-at)
                              (?author :user/display-name ?author-name))
                      :order-by ((?created-at . :desc))
                      :limit 5)
                  :db (kairos-cms/db:get-db))))
    (subseq (mapcar (lambda (row)
                      (list :id (cdr (assoc '?id row :test #'eq))
                            :title (cdr (assoc '?title row :test #'eq))
                            :slug (cdr (assoc '?slug row :test #'eq))
                            :author (cdr (assoc '?author-name row :test #'eq))
                            :created-at (cdr (assoc '?created-at row :test #'eq))))
                    results)
            0 (min count (length results)))))

(defun update-post (id &key title body published)
  "Update a post by asserting new values.
For :card-one attributes, Kairos automatically retracts old values."
  (let ((now (get-universal-time))
        (datoms nil))
    (when title
      (push (kairos/datom:make-datom id :post/title title) datoms)
      (push (kairos/datom:make-datom id :post/slug (slugify title)) datoms))
    (when body
      (push (kairos/datom:make-datom id :post/body body) datoms))
    (when (not (null published))
      (push (kairos/datom:make-datom id :post/published published) datoms))
    (push (kairos/datom:make-datom id :post/updated-at now) datoms)
    (kairos-cms/db:transact (remove nil (nreverse datoms)))
    id))

(defun delete-post (id)
  "Delete a post by retracting all its datoms."
  (let ((entity (kairos/transactor:view-lookup-entity (kairos-cms/db:get-db) id)))
    (when entity
      (kairos-cms/db:transact
       (mapcar (lambda (d)
                 (kairos/datom:make-datom
                  (kairos/datom:datom-e d)
                  (kairos/datom:datom-a d)
                  (kairos/datom:datom-v d)
                  0 nil))
               entity))
      t)))

;; ── Time travel ──

(defun post-history (id)
  "Show the full history of a post using DB-HISTORY.
Returns a list of (tx-id attribute value added-p) tuples showing
every assertion and retraction over time."
  (let ((history-db (kairos/transactor:db-history (kairos-cms/db:get-db))))
    (let ((datoms (kairos/transactor:view-lookup-entity history-db id)))
      (mapcar (lambda (d)
                (list :tx (kairos/datom:datom-tx d)
                      :attr (kairos/datom:datom-a d)
                      :value (kairos/datom:datom-v d)
                      :added (kairos/datom:datom-added-p d)))
              (sort datoms #'< :key #'kairos/datom:datom-tx)))))

(defun post-revisions (id)
  "Count how many times a post has been revised (updated-at changes).
Uses DB-HISTORY to see all past values of :post/updated-at."
  (let ((history-db (kairos/transactor:db-history (kairos-cms/db:get-db))))
    (let ((datoms (remove-if-not
                   (lambda (d) (eq (kairos/datom:datom-a d) :post/updated-at))
                   (kairos/transactor:view-lookup-entity history-db id))))
      (length (remove-if-not #'kairos/datom:datom-added-p datoms)))))

;; ── Aggregates ──

(defun post-count ()
  "Count total posts using the :count aggregate."
  (let ((results (kairos/query/executor:execute-query
                  '(q :select ((:count ?id))
                      :where ((?id :post/title ?title)))
                  :db (kairos-cms/db:get-db))))
    (cdr (assoc '?id (first results) :test #'eq))))

(defun posts-by-author (author-id)
  "Find all posts by a specific author using a Datalog query with a
constant entity binding."
  (let ((results (kairos/query/executor:execute-query
                  `(q :select (?id ?title ?slug)
                      :where ((?id :post/title ?title)
                              (?id :post/slug ?slug)
                              (?id :post/author ,author-id)))
                  :db (kairos-cms/db:get-db))))
    (mapcar (lambda (row)
              (list :id (cdr (assoc '?id row :test #'eq))
                    :title (cdr (assoc '?title row :test #'eq))
                    :slug (cdr (assoc '?slug row :test #'eq))))
            results)))

(defun post-word-count (body)
  "Count words in a post body."
  (length (cl-ppcre:split "\\s+" body :limit (1+ most-positive-fixnum))))

(defun posts-with-word-counts ()
  "Return all posts with their word counts.
Demonstrates computing derived data over query results."
  (let ((posts (all-posts)))
    (mapcar (lambda (p)
              (let* ((id (getf p :id))
                     (post (get-post id))
                     (body (getf post :post/body)))
                (append p (list :word-count (post-word-count body)))))
            posts)))

;; ── Comments ──

(defun create-comment (post-id author-id body)
  "Create a comment on a post."
  (let ((id (next-entity-id))
        (now (get-universal-time)))
    (kairos-cms/db:transact
     (list (kairos/datom:make-datom id :comment/body body)
           (kairos/datom:make-datom id :comment/author author-id)
           (kairos/datom:make-datom id :comment/post post-id)
           (kairos/datom:make-datom id :comment/created-at now)))
    id))

(defun post-comments (post-id)
  "Get all comments for a post using a Datalog query."
  (let ((results (kairos/query/executor:execute-query
                  `(q :select (?id ?body ?author-name ?created-at)
                      :where ((?id :comment/body ?body)
                              (?id :comment/author ?author)
                              (?id :comment/post ,post-id)
                              (?id :comment/created-at ?created-at)
                              (?author :user/display-name ?author-name))
                      :order-by ((?created-at . :asc)))
                  :db (kairos-cms/db:get-db))))
    (mapcar (lambda (row)
              (list :id (cdr (assoc '?id row :test #'eq))
                    :body (cdr (assoc '?body row :test #'eq))
                    :author (cdr (assoc '?author-name row :test #'eq))
                    :created-at (cdr (assoc '?created-at row :test #'eq))))
            results)))

;; ── Tags (many-to-many) ──

(defun create-tag (name &key (color "#333333"))
  "Create a new tag."
  (let ((id (next-entity-id)))
    (kairos-cms/db:transact
     (list (kairos/datom:make-datom id :tag/name name)
           (kairos/datom:make-datom id :tag/color color)))
    id))

(defun add-tag-to-post (post-id tag-id)
  "Associate a tag with a post (:card-many attribute)."
  (kairos-cms/db:transact
   (list (kairos/datom:make-datom post-id :post/tag tag-id))))

(defun post-tags (post-id)
  "Get all tags for a post using a Datalog query with ref joins."
  (let ((results (kairos/query/executor:execute-query
                  `(q :select (?tag-id ?name ?color)
                      :where ((,post-id :post/tag ?tag-id)
                              (?tag-id :tag/name ?name)
                              (?tag-id :tag/color ?color)))
                  :db (kairos-cms/db:get-db))))
    (mapcar (lambda (row)
              (list :id (cdr (assoc '?tag-id row :test #'eq))
                    :name (cdr (assoc '?name row :test #'eq))
                    :color (cdr (assoc '?color row :test #'eq))))
            results)))

(defun posts-by-tag (tag-name)
  "Find all posts with a given tag using a multi-join Datalog query."
  (let ((results (kairos/query/executor:execute-query
                  `(q :select (?id ?title ?slug ?author-name)
                      :where ((?id :post/title ?title)
                              (?id :post/slug ?slug)
                              (?id :post/author ?author)
                              (?id :post/tag ?tag)
                              (?tag :tag/name ,tag-name)
                              (?author :user/display-name ?author-name)))
                  :db (kairos-cms/db:get-db))))
    (mapcar (lambda (row)
              (list :id (cdr (assoc '?id row :test #'eq))
                    :title (cdr (assoc '?title row :test #'eq))
                    :slug (cdr (assoc '?slug row :test #'eq))
                    :author (cdr (assoc '?author-name row :test #'eq))))
            results)))
