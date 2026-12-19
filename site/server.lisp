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

(defun home (app session env)
  (declare (ignore app env))
  (let* ((key "{mission}")
         (at (search key *template*))
         (demo (fx:render (fx:session-component session "mission"))))
    (list 200 '(:content-type "text/html; charset=utf-8" :cache-control "no-store"
                :x-frame-options "DENY" :referrer-policy "no-referrer")
          (list (fx:render-page
                 :title "Kairos | A database that remembers"
                 :csrf-token (fx:session-csrf-token session)
                 :head-html "<link rel='icon' href='/brand/icon.png'>
<link rel='stylesheet' href='/static/site.css'>
<meta name='description' content='An immutable database for Common Lisp. Query any recorded transaction with Datalog and compare snapshots.'>
<meta property='og:title' content='Kairos | A database that remembers'>
<meta property='og:image' content='/brand/social.png'>"
                 :body-html (concatenate 'string (subseq *template* 0 at) demo
                                         (subseq *template* (+ at (length key)))))))))

(defun site-routes (handler)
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
        ((or (and (eq method :get)
                  (member path '("/" "/sse" "/static/site.css" "/static/epoch.webp"
                                 "/static/newsreader-normal.woff2" "/static/newsreader-italic.woff2"
                                 "/static/manrope-normal.woff2" "/static/ibm-plex-mono.woff2"
                                 "/static/newsreader-OFL.txt" "/static/manrope-OFL.txt"
                                 "/static/ibm-plex-mono-OFL.txt") :test #'equal))
             (and (eq method :post) (equal path "/action/mission/visit")))
         (funcall handler env))
        (t '(404 (:content-type "text/plain") ("Not found")))))))

(defvar *stopping* nil)
(let* ((port (parse-integer (or (uiop:getenv "PORT") "5311")))
       (app (fx:make-fluxion-app :port port :server :hunchentoot :static-dir (truename "static/")
                                 :session-cookie-name "kairos-site-sid" :session-ttl 1800
                                 :reactive-scope :session :parameter-keys :string
                                 :request-log nil :max-streams 32 :listen-backlog 64)))
  (fx:add-middleware app #'site-routes)
  (fx:register-component-factory app "mission" (lambda () (make-instance 'mission)) :recover t)
  (dolist (signal (list sb-unix:sigint sb-unix:sigterm))
    (sb-sys:enable-interrupt signal
      (lambda (&rest args) (declare (ignore args)) (setf *stopping* t))))
  (unwind-protect
       (progn
         (fx:start app #'home :address "127.0.0.1" :debug nil)
         (format t "~&Kairos preview http://127.0.0.1:~D/~%" port)
         (finish-output)
         (loop until *stopping* do (sleep .2)))
    (fx:stop app)))
