;;;; demo/kairos-cms/src/org-html.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; A lightweight Org-mode to HTML converter.
;;;; Supports: headings, paragraphs, lists, code blocks, inline code,
;;;; tables, bold/italic/verbatim, source blocks, links, and comments.
;;;; Not a full Org parser - just enough for the user guide.

(in-package #:kairos-cms/org-html)

(defvar *src-lang* nil
  "Current source block language, or NIL.")

(defun org-to-html (text)
  "Convert Org-mode TEXT to HTML string."
  (let ((lines (split-lines text))
        (html nil)
        (i 0))
    (loop while (< i (length lines)) do
      (let ((line (aref lines i)))
        (cond
         ;; Skip empty lines
         ((blank-line-p line)
          (incf i))
         ;; Headings
         ((heading-line-p line)
          (multiple-value-bind (level title) (parse-heading line)
            (push (format-heading level title) html))
          (incf i))
         ;; Source blocks
         ((source-block-start-p line)
          (multiple-value-bind (html-block new-i) (parse-source-block lines i)
            (push html-block html)
            (setf i new-i)))
         ;; Tables
         ((table-line-p line)
          (multiple-value-bind (html-table new-i) (parse-table lines i)
            (push html-table html)
            (setf i new-i)))
         ;; Unordered lists
         ((unordered-list-p line)
          (multiple-value-bind (html-list new-i) (parse-unordered-list lines i)
            (push html-list html)
            (setf i new-i)))
         ;; Ordered lists
         ((ordered-list-p line)
          (multiple-value-bind (html-list new-i) (parse-ordered-list lines i)
            (push html-list html)
            (setf i new-i)))
         ;; Comments (lines starting with #)
         ((comment-line-p line)
          (incf i))
         ;; Org meta lines (#+TITLE, etc)
         ((org-meta-p line)
          (incf i))
         ;; Regular paragraph
         (t
          (multiple-value-bind (html-para new-i) (parse-paragraph lines i)
            (push html-para html)
            (setf i new-i))))))
    (apply #'concatenate 'string (nreverse html))))

(defun split-lines (text)
  "Split TEXT into a vector of lines (without newlines)."
  (let ((lines nil))
    (with-input-from-string (s text)
      (loop for line = (read-line s nil nil)
            while line do (push line lines)))
    (coerce (nreverse lines) 'vector)))

(defun blank-line-p (line)
  "Return T if LINE is empty or whitespace only."
  (or (null line)
      (string= (string-trim '(#\Space #\Tab) line) "")))

(defun heading-line-p (line)
  "Return T if LINE starts with one or more * characters."
  (and (> (length line) 0)
       (char= (char line 0) #\*)
       (every (lambda (c) (char= c #\*))
              (subseq line 0 (or (position #\Space line) (length line))))))

(defun parse-heading (line)
  "Parse a heading line, returning (level title)."
  (let* ((stars (count #\* line :from-end t :end (position #\Space line)))
         (title (string-trim '(#\Space) (subseq line stars))))
    (values stars (format-inline title))))

(defun format-heading (level title)
  "Format a heading as HTML."
  (let ((id (slugify title)))
    (format nil "<h~A id=\"~A\">~A</h~A>~%" level id title level)))

(defun slugify (text)
  "Convert text to a URL-friendly anchor ID."
  (with-output-to-string (s)
    (loop for c across (string-downcase text)
          do (cond ((alphanumericp c) (princ c s))
                   ((char= c #\Space) (princ #\- s))))))

(defun source-block-start-p (line)
  "Return T if LINE starts a source block: #+begin_src"
  (let ((trimmed (string-trim '(#\Space #\Tab) line)))
    (and (>= (length trimmed) 11)
         (string-equal (subseq trimmed 0 11) "#+begin_src"))))

(defun parse-source-block (lines start)
  "Parse a source block starting at START.  Returns (html, next-index)."
  (let* ((first-line (aref lines start))
         (lang (parse-src-lang first-line))
         (code-lines nil)
         (i (1+ start)))
    (loop while (< i (length lines)) do
      (let ((line (aref lines i)))
        (when (source-block-end-p line)
          (return))
        (push line code-lines)
        (incf i)))
    (incf i)
    (let ((code (format nil "~{~A~^~%~}" (nreverse code-lines))))
      (values
       (format nil "<pre class=\"src~@[ src-~A~]\"><code>~A</code></pre>~%"
               lang (escape-html code))
       i))))

(defun parse-src-lang (line)
  "Extract the language from a #+begin_src line."
  (let* ((trimmed (string-trim '(#\Space #\Tab) line))
         (rest (string-trim '(#\Space #\Tab) (subseq trimmed 11))))
    (subseq rest 0 (or (position #\Space rest) (length rest)))))

(defun source-block-end-p (line)
  "Return T if LINE ends a source block: #+end_src"
  (let ((trimmed (string-trim '(#\Space #\Tab) line)))
    (and (>= (length trimmed) 9)
         (string-equal (subseq trimmed 0 9) "#+end_src"))))

(defun table-line-p (line)
  "Return T if LINE looks like a table row (starts with |)."
  (and (> (length line) 0)
       (char= (char line 0) #\|)))

(defun parse-table (lines start)
  "Parse a table starting at START.  Returns (html, next-index)."
  (let ((rows nil)
        (has-header nil)
        (i start))
    (loop while (< i (length lines)) do
      (let ((line (aref lines i)))
        (unless (table-line-p line) (return))
        (cond
         ;; Separator row: the row before it is the header
         ((separator-row-p line)
          (setf has-header t))
         (t
          (push (parse-table-row line) rows)))
        (incf i)))
    (let ((all-rows (nreverse rows)))
      (if has-header
          ;; First row is header
          (let ((header (car all-rows))
                (body (cdr all-rows)))
            (values
             (format nil "<table>~%<thead><tr>~{<th>~A</th>~}</tr></thead>~%<tbody>~%~{<tr>~{<td>~A</td>~}</tr>~%~}</tbody>~%</table>~%"
                     header body)
             i))
          ;; No header
          (values
           (format nil "<table>~%<tbody>~%~{<tr>~{<td>~A</td>~}</tr>~%~}</tbody>~%</table>~%"
                   all-rows)
           i)))))

(defun separator-row-p (line)
  "Return T if LINE is a table separator row (|---+---|)."
  (every (lambda (c) (member c '(#\| #\- #\+ #\Space #\Tab)))
         line))

(defun parse-table-row (line)
  "Parse a table row into a list of cell HTML strings."
  (let ((cells (split-string (string-trim '(#\Space #\Tab #\|) line) #\|)))
    (mapcar (lambda (cell)
              (format-inline (string-trim '(#\Space #\Tab) cell)))
            cells)))

(defun unordered-list-p (line)
  "Return T if LINE starts with - or * followed by space."
  (and (> (length line) 1)
       (member (char line 0) '(#\- #\*))
       (char= (char line 1) #\Space)))

(defun ordered-list-p (line)
  "Return T if LINE starts with a number followed by . or )"
  (and (> (length line) 2)
       (digit-char-p (char line 0))
       (let ((dot-pos (or (position #\. line) (position #\) line))))
         (and dot-pos
              (every #'digit-char-p (subseq line 0 dot-pos))
              (char= (char line (1+ dot-pos)) #\Space)))))

(defun parse-unordered-list (lines start)
  "Parse an unordered list starting at START."
  (let ((items nil)
        (i start))
    (loop while (< i (length lines)) do
      (let ((line (aref lines i)))
        (unless (unordered-list-p line) (return))
        (push (format-inline (string-trim '(#\Space #\Tab) (subseq line 2)))
              items)
        (incf i)))
    (values
     (format nil "<ul>~%~{<li>~A</li>~%~}</ul>~%" (nreverse items))
     i)))

(defun parse-ordered-list (lines start)
  "Parse an ordered list starting at START."
  (let ((items nil)
        (i start))
    (loop while (< i (length lines)) do
      (let ((line (aref lines i)))
        (unless (ordered-list-p line) (return))
        (let ((dot-pos (or (position #\. line) (position #\) line))))
          (push (format-inline (string-trim '(#\Space #\Tab)
                                             (subseq line (1+ dot-pos))))
                items))
        (incf i)))
    (values
     (format nil "<ol>~%~{<li>~A</li>~%~}</ol>~%" (nreverse items))
     i)))

(defun comment-line-p (line)
  "Return T if LINE is a comment (starts with # but not #+)."
  (and (> (length line) 0)
       (char= (char line 0) #\#)
       (or (<= (length line) 1)
           (not (char= (char line 1) #\+)))))

(defun org-meta-p (line)
  "Return T if LINE is an org meta line (#+TITLE, #+OPTIONS, etc)."
  (and (> (length line) 1)
       (char= (char line 0) #\#)
       (char= (char line 1) #\+)))

(defun parse-paragraph (lines start)
  "Parse a paragraph starting at START.  Collects consecutive non-empty,
non-special lines into a single <p>."
  (let ((para-lines nil)
        (i start))
    (loop while (< i (length lines)) do
      (let ((line (aref lines i)))
        (when (or (blank-line-p line)
                  (heading-line-p line)
                  (source-block-start-p line)
                  (table-line-p line)
                  (unordered-list-p line)
                  (ordered-list-p line)
                  (comment-line-p line)
                  (org-meta-p line))
          (return))
        (push line para-lines)
        (incf i)))
    (values
     (format nil "<p>~A</p>~%"
             (format-inline (format nil "~{~A~^ ~}" (nreverse para-lines))))
     i)))

;;; ── Inline formatting ──

(defun replace-org-links (text)
  "Replace [[url][label]] and [[url]] with <a> tags.
Uses a simple scanner approach."
  (let ((result "")
        (i 0)
        (len (length text)))
    (loop while (< i len) do
      (if (and (< i (1- len))
               (char= (char text i) #\[)
               (char= (char text (1+ i)) #\[))
          ;; Found [[ - look for matching ]]
          (let ((close (search "]]" text :start2 (+ i 2))))
            (if close
                ;; Found ]] - check for ][ separator
                (let* ((sep (search "][" text :start2 (+ i 2) :end2 close))
                       (url (if sep
                                (subseq text (+ i 2) sep)
                                (subseq text (+ i 2) close)))
                       (label (if sep
                                  (subseq text (+ sep 2) close)
                                  url)))
                  (setf result (concatenate 'string result
                                            (format nil "<a href=\"~A\">~A</a>" url label)))
                  (setf i (+ close 2)))
                ;; No closing ]], just copy the char
                (progn
                  (setf result (concatenate 'string result (string (char text i))))
                  (incf i))))
          (progn
            (setf result (concatenate 'string result (string (char text i))))
            (incf i))))
    result))

(defun format-inline (text)
  "Process inline formatting: =code=, *bold*, /italic/, [[link][label]].
HTML-escapes the text first, then applies formatting tags.
Links are processed first to protect URLs from italic/bold matching."
  (let ((result (escape-html text)))
    ;; Links FIRST: [[url][label]] -> <a href="url">label</a>
    (setf result (replace-org-links result))
    ;; Verbatim/code: =text= -> <code>text</code>
    (setf result (cl-ppcre:regex-replace-all "=([^=]+)=" result "<code>\\1</code>"))
    ;; Bold: *text* -> <strong>text</strong>
    (setf result (cl-ppcre:regex-replace-all "\\*([^*]+)\\*" result "<strong>\\1</strong>"))
    ;; Italic: /text/ -> <em>text</em>
    ;; Only match when preceded by start, space, or > (not inside a URL/tag)
    (setf result (cl-ppcre:regex-replace-all "(^| |>)/([^/ <]+?)/( |<|$|[.,;:!?)] )"
                                    result "\\1<em>\\2</em>\\3"))
    result))

(defun escape-html (text)
  "Escape HTML special characters in TEXT."
  (with-output-to-string (s)
    (loop for c across text do
      (case c
        (#\< (princ "&lt;" s))
        (#\> (princ "&gt;" s))
        (#\& (princ "&amp;" s))
        (#\" (princ "&quot;" s))
        (t (princ c s))))))

(defun split-string (string delimiter)
  "Split STRING by DELIMITER character, returning a list of substrings."
  (let ((parts nil)
        (start 0))
    (loop for i from 0 below (length string) do
      (when (char= (char string i) delimiter)
        (push (subseq string start i) parts)
        (setf start (1+ i))))
    (push (subseq string start) parts)
    (nreverse parts)))
