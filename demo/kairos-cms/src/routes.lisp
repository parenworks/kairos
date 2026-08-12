;;;; demo/kairos-cms/src/routes.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; HTTP routes for the CMS.  Uses Clack directly with a simple
;;;; path-based router.  Each route demonstrates a different Kairos
;;;; capability.

(in-package #:kairos-cms/routes)

;;; ── HTML helpers ──

(defun layout (title body)
  "Wrap BODY in the standard HTML page layout."
  (cl-who:with-html-output-to-string (*standard-output* nil :prologue t)
    (:html :lang "en"
      (:head
        (:meta :charset "utf-8")
        (:meta :name "viewport" :content "width=device-width, initial-scale=1")
        (:title (cl-who:fmt "Kairos CMS - ~A" title))
        (:link :rel "stylesheet" :href "/static/style.css"))
      (:body
        (:nav :class "navbar"
          (:a :href "/" "Home")
          " | "
          (:a :href "/posts" "All Posts")
          " | "
          (:a :href "/users" "Users")
          " | "
          (:a :href "/admin" "Admin")
          " | "
          (:a :href "/guide" "Guide")
          " | "
          (:a :href "/about" "About")
          " | "
          (:a :href "#" :id "theme-toggle" :onclick "toggleTheme();return false"
              "Dark"))
        (:main :class "content" (cl-who:str body))
        (:footer :class "footer"
          (:p "Powered by "
              (:a :href "https://github.com/parenworks/kairos" "Kairos")
              " - an immutable temporal database for Common Lisp"))
        (:script :type "text/javascript"
          (cl-who:str *theme-js*))))))

(defun render-post-list (posts)
  "Render a list of posts as HTML."
  (cl-who:with-html-output-to-string (*standard-output*)
    (:ul :class "post-list"
      (dolist (p posts)
        (let ((slug (getf p :slug))
              (title (getf p :title))
              (author (getf p :author))
              (created-at (getf p :created-at)))
          (cl-who:htm
            (:li
              (:a :href (format nil "/posts/~A" slug)
                  (cl-who:str title))
              (cl-who:fmt " by ~A" (or author "Unknown"))
              (when created-at
                (cl-who:fmt " - ~A" (format-timestamp created-at))))))))))

(defun render-post (post)
  "Render a single post as HTML."
  (let ((title (getf post :post/title))
        (body (getf post :post/body))
        (author (getf post :post/author-name))
        (created-at (getf post :post/created-at))
        (cover-hash (getf post :post/cover-hash))
        (post-id (getf post :id)))
    (cl-who:with-html-output-to-string (*standard-output*)
      (:article :class "post"
        (when cover-hash
          (cl-who:htm
            (:img :src (kairos-cms/blob-store:image-path cover-hash)
                  :alt title :class "cover-image")))
        (:h1 (cl-who:str title))
        (:p :class "post-meta"
          (cl-who:fmt "By ~A on ~A" (or author "Unknown")
                      (format-timestamp (or created-at 0))))
        (:div :class "post-body"
          (:pre (cl-who:str (or body "")))))
      ;; Comments
      (let ((comments (kairos-cms/models:post-comments post-id)))
        (cl-who:htm
          (:section :class "comments"
            (:h2 "Comments")
            (cond
             (comments
              (cl-who:htm
                (:ul
                  (dolist (c comments)
                    (cl-who:htm
                      (:li
                        (:p (cl-who:str (getf c :body)))
                        (:p :class "comment-meta"
                          (cl-who:fmt "By ~A on ~A"
                                      (or (getf c :author) "Anonymous")
                                      (format-timestamp (getf c :created-at)))))))))
             (t
              (cl-who:htm (:p "No comments yet.")))))))
      ;; Tags
      (let ((tags (kairos-cms/models:post-tags post-id)))
        (when tags
          (cl-who:htm
            (:section :class "tags"
              (:h3 "Tags")
              (:ul :class "tag-list"
                (dolist (tg tags)
                  (cl-who:htm
                    (:li :style (format nil "color: ~A" (getf tg :color))
                      (:a :href (format nil "/tags/~A" (getf tg :name))
                          (cl-who:str (getf tg :name)))))))))))))))

(defun format-timestamp (universal-time)
  "Format a universal time as a human-readable string."
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time universal-time)
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D"
            year month day hour min)))

;;; ── Response helpers ──

(defun html-response (html &key (status 200))
  "Build a Clack response for an HTML page."
  (list status
        (list :content-type "text/html; charset=utf-8")
        (list html)))

(defun not-found ()
  "Return a 404 response."
  (html-response (layout "Not Found"
                   (cl-who:with-html-output-to-string (*standard-output*)
                     (:h1 "404")
                     (:p "Page not found.")))
                 :status 404))

(defun redirect (path)
  "Return a 302 redirect response."
  (list 302 (list :location path) nil))

;;; ── Route handlers ──

(defun handle-home ()
  "Home page: show recent posts."
  (let ((posts (kairos-cms/models:recent-posts 5)))
    (html-response
     (layout "Home"
       (cl-who:with-html-output-to-string (*standard-output*)
         (:h1 "Kairos CMS")
         (:p "A demo content management system built on "
             (:a :href "https://github.com/parenworks/kairos" "Kairos")
             ", an immutable temporal database for Common Lisp.")
         (:h2 "Recent Posts")
         (cl-who:str (render-post-list posts))
         (:p (:a :href "/posts" "View all posts")))))))

(defun handle-post-list ()
  "List all posts."
  (let ((posts (kairos-cms/models:all-posts :published-only t)))
    (html-response
     (layout "All Posts"
       (cl-who:with-html-output-to-string (*standard-output*)
         (:h1 "All Posts")
         (cl-who:str (render-post-list posts)))))))

(defun handle-post (slug)
  "Show a single post by slug."
  (let ((post (kairos-cms/models:post-by-slug slug)))
    (if post
        (html-response
         (layout (or (getf post :post/title) "Post")
           (render-post post)))
        (not-found))))

(defun handle-user-list ()
  "List all users."
  (let ((users (kairos-cms/models:all-users)))
    (html-response
     (layout "Users"
       (cl-who:with-html-output-to-string (*standard-output*)
         (:h1 "Users")
         (:ul
           (dolist (u users)
             (cl-who:htm
               (:li
                 (cl-who:fmt "~A (~A)"
                             (or (getf u :user/display-name) "Unknown")
                             (or (getf u :user/username) "")))))))))))

(defun handle-image (hex-hash)
  "Serve a binary image from the block store."
  (let ((data (kairos-cms/blob-store:get-image hex-hash)))
    (if data
        (let ((mime (kairos-cms/blob-store:get-image-mime-type hex-hash)))
          (list 200
                (list :content-type mime)
                (list data)))
        (not-found))))

(defun handle-tag (tag-name)
  "Show posts with a specific tag."
  (let ((posts (kairos-cms/models:posts-by-tag tag-name)))
    (html-response
     (layout (format nil "Tag: ~A" tag-name)
       (cl-who:with-html-output-to-string (*standard-output*)
         (:h1 (cl-who:fmt "Posts tagged: ~A" tag-name))
         (cl-who:str (render-post-list posts)))))))

(defun handle-admin ()
  "Admin page showing database stats and time travel demo."
  (let ((post-count (kairos-cms/models:post-count))
        (posts (kairos-cms/models:posts-with-word-counts)))
    (html-response
     (layout "Admin"
       (cl-who:with-html-output-to-string (*standard-output*)
         (:h1 "Admin Dashboard")
         (:section
           (:h2 "Database Statistics")
           (:p (cl-who:fmt "Total posts: ~A" post-count))
           (:p (cl-who:fmt "Total users: ~A" (length (kairos-cms/models:all-users)))))
         (:section
           (:h2 "Posts with Word Counts (Aggregate Demo)")
           (:table :border "1"
             (:tr (:th "Title") (:th "Author") (:th "Words"))
             (dolist (p posts)
               (cl-who:htm
                 (:tr
                   (:td (:a :href (format nil "/posts/~A" (getf p :slug))
                            (cl-who:str (getf p :title))))
                   (:td (cl-who:str (or (getf p :author) "Unknown")))
                   (:td (cl-who:fmt "~A" (getf p :word-count)))))))
         (:section
           (:h2 "Time Travel Demo")
           (:p "Each post's edit history is tracked by Kairos. "
               "The database can be queried as-of any past transaction.")
           (:p (:a :href "/history" "View post revision history")))))))))

(defun handle-history ()
  "Show time travel history for all posts."
  (let ((posts (kairos-cms/models:all-posts)))
    (html-response
     (layout "History"
       (cl-who:with-html-output-to-string (*standard-output*)
         (:h1 "Post History (Time Travel)")
         (:p "Kairos stores every assertion and retraction. "
             "Below is the complete edit history for each post.")
         (dolist (p posts)
           (let* ((id (getf p :id))
                  (history (kairos-cms/models:post-history id))
                  (revisions (kairos-cms/models:post-revisions id)))
             (cl-who:htm
               (:section :class "post-history"
                 (:h2 (cl-who:str (getf p :title)))
                 (:p (cl-who:fmt "Revisions: ~A" revisions))
                 (:table :border "1"
                   (:tr (:th "Tx") (:th "Attribute") (:th "Value") (:th "Action"))
                   (dolist (h history)
                     (cl-who:htm
                       (:tr
                         (:td (cl-who:fmt "~A" (getf h :tx)))
                         (:td (cl-who:fmt "~A" (getf h :attr)))
                         (:td (cl-who:fmt "~A" (getf h :value)))
                         (:td (if (getf h :added) "assert" "retract")))))))))))))))

(defun handle-about ()
  "About page describing Kairos features."
  (html-response
   (layout "About"
     (cl-who:with-html-output-to-string (*standard-output*)
       (:h1 "About Kairos CMS")
       (:p "This CMS demonstrates the following Kairos features:")
       (:ul
         (:li "Immutable EAV data model with automatic indexing")
         (:li "Datalog queries with joins, filters, and aggregates")
         (:li "Time travel: query the database as-of any past transaction")
         (:li "Content-addressed binary storage for images")
         (:li "Schema evolution via migrations")
         (:li "Thread-safe cache for concurrent access")
         (:li "Streaming query results for large datasets"))
       (:h2 "Try It")
       (:p "Browse posts, view post history, check the admin dashboard
           for aggregate statistics, and explore the tag system.")))))

;;; ── User Guide (Org-mode to HTML) ──

(defun guide-directory ()
  "Return the path to the guide/ directory.
Tries ASDF first, falls back to *load-truename*."
  (or (ignore-errors
       (merge-pathnames "guide/"
                        (asdf:system-source-directory :kairos-cms)))
      (merge-pathnames
       (make-pathname :directory '(:relative :back "guide"))
       (or *load-truename* *compile-file-truename*
           #P"./src/routes.lisp"))))

(defvar *guide-parts*
  '(("01-getting-started" . "Getting Started")
    ("02-data-model" . "The Data Model")
    ("03-schema" . "Schema Definition")
    ("04-transactions" . "Transactions")
    ("05-queries" . "Datalog Queries")
    ("06-indexes" . "Indexes")
    ("07-time-travel" . "Time Travel")
    ("08-storage" . "Storage and Persistence")
    ("09-wire-protocol" . "The Wire Protocol")
    ("10-migrations" . "Schema Migration")
    ("11-binary-storage" . "Binary Storage")
    ("12-api-reference" . "API Reference"))
  "List of (slug . title) pairs for the 12 guide parts.")

(defun guide-file-path (slug)
  "Return the full path to a guide org file."
  (merge-pathnames (concatenate 'string slug ".org")
                   (guide-directory)))

(defun handle-guide-index ()
  "Index page listing all guide parts."
  (html-response
   (layout "User Guide"
     (cl-who:with-html-output-to-string (*standard-output*)
       (:h1 "Kairos User Guide")
       (:p "A complete guide to the Kairos temporal database.")
       (:ol
         (dolist (part *guide-parts*)
           (cl-who:htm
             (:li
               (:a :href (format nil "/guide/~A" (car part))
                   (cl-who:str (cdr part)))))))))))

(defun handle-guide-page (slug)
  "Render a single guide page from an org file."
  (let ((title (cdr (assoc slug *guide-parts* :test #'string=)))
        (file (guide-file-path slug)))
    (if (and title (probe-file file))
        (let ((html-content (kairos-cms/org-html:org-to-html
                             (read-file-string file))))
          (html-response
           (layout (format nil "Guide: ~A" title)
             (cl-who:with-html-output-to-string (*standard-output*)
               (:div :class "guide"
                 (:a :href "/guide" "Back to Guide Index")
                 (cl-who:str html-content))
               (:nav :class "guide-nav"
                 (cl-who:str (guide-nav-links slug)))))))
        (not-found))))

(defun guide-nav-links (slug)
  "Render previous/next navigation links for a guide page."
  (let* ((parts (mapcar #'car *guide-parts*))
         (pos (position slug parts :test #'string=))
         (prev (and pos (> pos 0) (nth (1- pos) *guide-parts*)))
         (next (and pos (< pos (1- (length parts)))
                    (nth (1+ pos) *guide-parts*))))
    (cl-who:with-html-output-to-string (*standard-output*)
      (when prev
        (cl-who:htm
          (:a :href (format nil "/guide/~A" (car prev))
              (cl-who:fmt "<< ~A" (cdr prev)))))
      (when (and prev next) (cl-who:str " | "))
      (when next
        (cl-who:htm
          (:a :href (format nil "/guide/~A" (car next))
              (cl-who:fmt "~A >>" (cdr next))))))))

(defun read-file-string (path)
  "Read a file and return its contents as a string."
  (with-open-file (s path :direction :input :external-format :utf-8)
    (let ((data (make-string (file-length s))))
      (read-sequence data s)
      data)))

;;; ── Router ──

(defun cms-app (env)
  "Clack application: route requests to handlers."
  (let ((path (getf env :path-info)))
    (handler-case
        (cond
          ;; Static files
          ((string= path "/static/style.css")
           (list 200 (list :content-type "text/css") (list *css*)))
          ;; Home
          ((string= path "/")
           (handle-home))
          ;; Post list
          ((string= path "/posts")
           (handle-post-list))
          ;; Users
          ((string= path "/users")
           (handle-user-list))
          ;; Admin
          ((string= path "/admin")
           (handle-admin))
          ;; History
          ((string= path "/history")
           (handle-history))
          ;; About
          ((string= path "/about")
           (handle-about))
          ;; Guide index
          ((string= path "/guide")
           (handle-guide-index))
          ;; Guide pages
          ((and (>= (length path) 7)
                (string= (subseq path 0 7) "/guide/"))
           (handle-guide-page (subseq path 7)))
          ;; Single post by slug
          ((and (>= (length path) 7)
                (string= (subseq path 0 7) "/posts/"))
           (handle-post (subseq path 7)))
          ;; Image serving
          ((and (>= (length path) 8)
                (string= (subseq path 0 8) "/images/"))
           (handle-image (subseq path 8)))
          ;; Tag pages
          ((and (>= (length path) 6)
                (string= (subseq path 0 6) "/tags/"))
           (handle-tag (subseq path 6)))
          ;; 404
          (t (not-found)))
      (error (e)
        (html-response
         (layout "Error"
           (cl-who:with-html-output-to-string (*standard-output*)
             (:h1 "Server Error")
             (:p (cl-who:fmt "~A" e))))
         :status 500)))))

(defvar *css*
  ":root {
  --bg: #fafafa;
  --fg: #2c3e50;
  --fg-muted: #7f8c8d;
  --navbar-bg: #2c3e50;
  --navbar-fg: #ecf0f1;
  --border: #ddd;
  --code-bg: #f4f4f4;
  --th-bg: #ecf0f1;
  --link: #2c3e50;
  --accent: #3498db;
}
body.dark {
  --bg: #1a1a2e;
  --fg: #d4d4d8;
  --fg-muted: #9090a8;
  --navbar-bg: #0f0f1e;
  --navbar-fg: #b0b0c8;
  --border: #333355;
  --code-bg: #12121f;
  --th-bg: #252540;
  --link: #c8a8e8;
  --accent: #c8a8e8;
}
body { font-family: Georgia, serif; max-width: 800px; margin: 0 auto; padding: 1em;
  background: var(--bg); color: var(--fg); transition: background 0.2s, color 0.2s; }
.navbar { padding: 1em; background: var(--navbar-bg); color: var(--navbar-fg);
  border-radius: 4px; margin-bottom: 1em; }
.navbar a { color: var(--navbar-fg); text-decoration: none; }
.navbar a:hover { text-decoration: underline; }
#theme-toggle { float: right; }
.content { min-height: 400px; }
.content a { color: var(--link); text-decoration: none; }
.content a:hover { text-decoration: underline; }
.footer { margin-top: 2em; padding-top: 1em; border-top: 1px solid var(--border);
  font-size: 0.8em; color: var(--fg-muted); }
.footer a { color: var(--accent); }
.post-list { list-style: none; padding: 0; }
.post-list li { padding: 0.5em 0; border-bottom: 1px solid var(--border); }
.post-list a { color: var(--link); text-decoration: none; font-weight: bold; }
.post-list a:hover { text-decoration: underline; }
.post h1 { color: var(--fg); }
.post-meta { color: var(--fg-muted); font-size: 0.9em; }
.post-body { line-height: 1.6; }
.cover-image { max-width: 100%; border-radius: 4px; margin-bottom: 1em; }
.comments { margin-top: 2em; padding-top: 1em; border-top: 1px solid var(--border); }
.comment-meta { color: var(--fg-muted); font-size: 0.8em; }
.tag-list { list-style: none; padding: 0; }
.tag-list li { display: inline; margin-right: 0.5em; }
.tag-list a { text-decoration: none; color: var(--accent); }
table { border-collapse: collapse; width: 100%; table-layout: fixed; }
th, td { padding: 0.5em 0.75em; text-align: left; vertical-align: top;
  border: 1px solid var(--border); overflow-wrap: break-word; word-wrap: break-word; }
th { background: var(--th-bg); font-weight: bold; }
.guide { line-height: 1.7; max-width: 750px; }
.guide h1 { color: var(--fg); border-bottom: 2px solid var(--border); padding-bottom: 0.3em; }
.guide h2 { color: var(--fg); margin-top: 1.5em; }
.guide h3 { color: var(--fg); }
.guide pre { background: var(--code-bg); padding: 1em; border-radius: 4px; overflow-x: auto;
  border: 1px solid var(--border); }
.guide pre code { font-family: monospace; font-size: 0.9em; color: var(--fg); }
.guide code { background: var(--code-bg); padding: 0.1em 0.3em; border-radius: 3px;
  font-family: monospace; color: var(--fg); }
.guide table { margin: 1em 0; table-layout: auto; }
.guide table th, .guide table td { text-align: left; }
.guide a { color: var(--accent); }
.guide-nav { margin-top: 2em; padding-top: 1em; border-top: 1px solid var(--border); }
.guide-nav a { text-decoration: none; color: var(--link); font-weight: bold; }"
  "CSS for the CMS.")

(defvar *theme-js*
  "function toggleTheme(){
  var b=document.body;
  var t=document.getElementById('theme-toggle');
  if(b.classList.contains('dark')){
    b.classList.remove('dark');
    t.textContent='Dark';
    localStorage.setItem('kairos-theme','light');
  }else{
    b.classList.add('dark');
    t.textContent='Light';
    localStorage.setItem('kairos-theme','dark');
  }
}
(function(){
  var s=localStorage.getItem('kairos-theme');
  if(s==='dark'){
    document.body.classList.add('dark');
    var t=document.getElementById('theme-toggle');
    if(t)t.textContent='Light';
  }
})();"
  "JavaScript for theme toggle with localStorage persistence.")
