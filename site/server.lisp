;;;; SPDX-License-Identifier: AGPL-3.0-or-later
(require :asdf)
(dolist (entry (list (cons "kairos" "../")
                     (cons "fluxion" (or (uiop:getenv "FLUXION_ROOT") "../../Fluxion/"))))
  (let ((dir (truename (uiop:ensure-directory-pathname (cdr entry)))))
    (push dir asdf:*central-registry*)
    (unless (equal dir (truename (asdf:system-source-directory (car entry))))
      (error "Expected ~A in ~A." (car entry) dir))))
(dolist (system '("kairos" "fluxion/hunchentoot" "fluxion/client"))
  (if (find-package :quicklisp)
      (uiop:symbol-call :quicklisp :quickload system :silent t)
      (asdf:load-system system)))

(defpackage #:kairos.site
  (:use #:cl)
  (:local-nicknames (#:fx #:fluxion)))
(in-package #:kairos.site)
(load "mission.lisp")

(defparameter *template* (uiop:read-file-string "index.html"))
(defparameter *runtime* (fluxion.client:client-js-string))

(defparameter *head* "<link rel='icon' href='/brand/icon.png'>
<link rel='stylesheet' href='/static/site.css'>
<meta name='description' content='An immutable database for Common Lisp. Query any recorded transaction with Datalog and compare snapshots.'>
<meta property='og:title' content='Kairos | A database that remembers'>
<meta property='og:image' content='https://kairos.paren.works/brand/social.png'>")

(defun page (session)
  (let* ((key "{mission}")
         (at (search key *template*))
         (demo (if session
                   (fx:render (fx:session-component session "mission"))
                   "<form action='/' method='get' onsubmit='location.reload(); return false'>The live demo is at capacity.
<button type='submit' class='commit'>Try again</button></form>"))
         (body (concatenate 'string (subseq *template* 0 at) demo
                            (subseq *template* (+ at (length key))))))
    (list 200 '(:content-type "text/html; charset=utf-8" :cache-control "no-store"
                :x-frame-options "DENY" :referrer-policy "no-referrer")
          (list (if session
                    (fx:render-page :title "Kairos | A database that remembers"
                                    :csrf-token (fx:session-csrf-token session)
                                    :head-html *head* :body-html body)
                    ;; No runtime or EventSource retries on the static fallback.
                    (spinneret:with-html-string
                      (:doctype)
                      (:html (:head (:meta :charset "utf-8")
                                    (:meta :name "viewport" :content "width=device-width, initial-scale=1")
                                    (:title "Kairos | A database that remembers")
                                    (:raw *head*))
                             (:body (:raw body)))))))))

(defun home (app session env)
  (declare (ignore app env))
  (page session))

(defun demo-handler (app handler limit)
  ;; Only GET / admits a new session. Serialize admission through publication,
  ;; never across a streaming response or an action.
  (let ((lock (bt:make-lock "Kairos demo admission")))
    (lambda (env)
      (let ((session (fluxion.server::get-or-create-session app env :existing-only t)))
        (cond
          ((equal (getf env :path-info) "/")
           (bt:with-lock-held (lock)
             (let ((capacity (fluxion.server:app-capacity app))
                   (queue (and session (fluxion.server:session-event-queue session))))
               (if (or (and (null session)
                            (bt:with-lock-held ((fx:app-session-lock app))
                              (>= (fluxion.server:app-session-count app) limit)))
                       (and (zerop (cdr (assoc :sse_available capacity)))
                            (or (null queue) (fluxion.server:eq-closed-p queue))))
                   (page nil)
                   (funcall handler env)))))
          (session (funcall handler env))
          ((equal (getf env :path-info) "/sse")
           (list 200 '(:content-type "text/event-stream" :cache-control "no-store")
                 (list (format nil "event: fluxion-expired~%data: {}~%~%"))))
          (t '(403 (:content-type "text/plain") ("Session expired"))))))))

(defun site-routes (handler demo)
  (lambda (env)
    (let ((path (getf env :path-info))
          (method (getf env :request-method)))
      (cond
        ((and (eq method :get) (equal path "/static/fluxion.js"))
         (list 200 '(:content-type "application/javascript; charset=utf-8") (list *runtime*)))
        ((and (eq method :get)
              (member path '("/brand/kairos-dark.svg" "/brand/mark.svg" "/brand/kairos.svg"
                             "/brand/icon.png" "/brand/social.png" "/brand/github.png") :test #'equal))
         (list 200 (list :content-type (if (equal (pathname-type path) "svg") "image/svg+xml" "image/png"))
               (truename (merge-pathnames (file-namestring path) #p"../brand/"))))
        ((or (and (eq method :get) (member path '("/" "/sse") :test #'equal))
             (and (eq method :post) (equal path "/action/mission/visit")))
         (funcall demo env))
        ((and (eq method :get)
              (member path '("/static/site.css" "/static/epoch.webp"
                             "/static/newsreader-normal.woff2" "/static/newsreader-italic.woff2"
                             "/static/manrope-normal.woff2" "/static/ibm-plex-mono.woff2"
                             "/static/newsreader-OFL.txt" "/static/manrope-OFL.txt"
                             "/static/ibm-plex-mono-OFL.txt") :test #'equal))
         (funcall handler env))
        (t '(404 (:content-type "text/plain") ("Not found")))))))

(defvar *stopping* nil)
(defun main ()
  (setf *default-pathname-defaults* (uiop:getcwd))
  (let* ((port (parse-integer (or (uiop:getenv "PORT") "5311")))
         (limit (parse-integer (or (uiop:getenv "KAIROS_SITE_SESSIONS") "512")))
         (app (fx:make-fluxion-app :port port :server :hunchentoot :static-dir (truename "static/")
                                   :session-cookie-name "kairos-site-sid" :session-ttl 1800
                                   :reactive-scope :session :parameter-keys :string
                                   :request-log nil :max-streams 32 :listen-backlog 64)))
    (check-type limit (integer 1 *))
    (fx:add-middleware app (lambda (handler)
                             (site-routes handler (demo-handler app handler limit))))
    (fx:register-component-factory app "mission" (lambda () (make-instance 'mission)) :recover t)
    (dolist (signal (list sb-unix:sigint sb-unix:sigterm))
      (sb-sys:enable-interrupt signal
        (lambda (&rest args) (declare (ignore args)) (setf *stopping* t))))
    (unwind-protect
         (progn
           (fx:start app #'home :address "127.0.0.1" :debug nil)
           (format t "~&Kairos site http://127.0.0.1:~D/~%" port)
           (finish-output)
           (loop until *stopping* do (sleep .2)))
      (fx:stop app))))

(let ((output (uiop:getenv "KAIROS_SITE_BUILD")))
  (if output
      (sb-ext:save-lisp-and-die output :executable t :save-runtime-options t
                               :toplevel (lambda ()
                                           (sb-ext:disable-debugger)
                                           (main)
                                           (sb-ext:exit)))
      (main)))
