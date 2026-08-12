;;;; demo/kairos-cms/start.lisp
;;;; Start script for the CMS demo.

(push #p"./" asdf:*central-registry*)
(push #p"./demo/kairos-cms/" asdf:*central-registry*)
(ql:quickload :kairos-cms :silent t)
(kairos-cms:start-server :port 5050 :seed t :memory t)
;; Keep the process alive
(loop (sleep 3600))
