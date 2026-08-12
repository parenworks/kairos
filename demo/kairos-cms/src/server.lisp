;;;; demo/kairos-cms/src/server.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Server entry point.  Provides a simple way to start the CMS
;;;; from the REPL or command line.

(in-package #:kairos-cms)

(defun run (&key (port 5000) (seed t) (memory t))
  "Start the CMS server with sensible defaults.
PORT is the HTTP port.
SEED populates the database with sample data if T.
MEMORY uses in-memory storage (no persistence) if T.
For persistent storage, use START-SERVER with :memory nil."
  (start-server :port port :seed seed :memory memory))
