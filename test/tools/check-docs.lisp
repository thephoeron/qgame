;;;; test/tools/check-docs.lisp

;;;; Copyright (c) 2026, the QGAME Authors.
;;;; See LICENSE for more information.

;;;; Evaluates the examples in the user manual, docs/*.md, and compares what they
;;;; do with what the manual says.  From the root of the repository, on SBCL:
;;;;   sbcl --non-interactive --no-userinit --load test/tools/check-docs.lisp
;;;; In a block marked lisp, a line that starts with ;; => gives the values of the
;;;; form above it, separated by commas; ;; prints: gives a line that the form
;;;; prints; ;; signals gives the type of the error that it signals; and ;; warns
;;;; says that it warns.  Blank space doesn't count.  Each page's examples run in
;;;; order, in a package of their own that uses CL and QGAME.  Lines end the same
;;;; with CR LF as with LF.  The script exits with 1 when an example does anything
;;;; else.  A block that calls ql:quickload is skipped, since it only loads QGAME,
;;;; which the script loads itself with ASDF: QGAME depends on nothing else.
;;;; A line of prose with a pipe that doesn't start and end with one is wrong too,
;;;; since Markdown can read it as a row of a table: write a ket's pipe as &#124;.

(require "asdf")
(push (uiop:getcwd) asdf:*central-registry*)
(asdf:load-system "qgame")

(defpackage #:qgame-docs
  (:use #:cl)
  (:documentation "The checker of the examples in QGAME's user manual."))

(in-package #:qgame-docs)

(defparameter *notes* '(";; =>" ";; prints:" ";; signals" ";; warns")
  "The prefixes of the lines that say what an example does.")

(defun lines-of (file)
  "The lines of FILE, without the carriage returns or spaces that may end them."
  (with-open-file (in file :external-format :utf-8)
    (loop for line = (read-line in nil)
          while line
          collect (string-right-trim '(#\Return #\Space #\Tab) line))))

(defun lisp-blocks (file)
  "The blocks marked lisp in FILE, each a list of lines."
  (let ((blocks '()) (block '()) (inside nil))
    (dolist (line (lines-of file) (nreverse blocks))
      (cond ((and inside (string= line "```"))
             (push (nreverse block) blocks)
             (setf inside nil))
            (inside (push line block))
            ((string= line "```lisp") (setf inside t block '()))))))

(defun stray-pipes (file)
  "The lines of FILE outside fenced code blocks that have a pipe but aren't
rows of a table, which start and end with one."
  (let ((inside nil))
    (loop for line in (lines-of file)
          if (starts-with-p "```" line)
            do (setf inside (not inside))
          else when (and (not inside)
                         (find #\| line)
                         (not (and (starts-with-p "|" line)
                                   (char= #\| (char line (1- (length line)))))))
                 collect line)))

(defun starts-with-p (prefix line)
  "True when LINE starts with PREFIX."
  (eql 0 (search prefix line)))

(defun note-p (line)
  "True when LINE says what an example does."
  (some (lambda (prefix) (starts-with-p prefix line)) *notes*))

(defun squeeze (string)
  "STRING without blank space."
  (remove-if (lambda (character) (member character '(#\Space #\Newline #\Tab #\Return)))
             string))

(defun outcome (form)
  "What FORM does: the text of its values, separated by commas, or the condition
that it signals; what it prints; and whether it warns."
  (let* ((warned nil)
         (result nil)
         (*print-case* :upcase)
         (printed (with-output-to-string (out)
                    (let ((*standard-output* out)
                          (*trace-output* out)
                          (*error-output* (make-broadcast-stream)))
                      (setf result
                            (handler-case
                                (handler-bind ((warning (lambda (warning)
                                                          (unless (typep warning 'style-warning)
                                                            (setf warned t))
                                                          (muffle-warning warning))))
                                  (format nil "~{~S~^, ~}" (multiple-value-list (eval form))))
                              (error (condition) condition)))))))
    (values result printed warned)))

(defun said (prefix notes)
  "The text after PREFIX in each of NOTES that starts with it."
  (loop for note in notes
        when (starts-with-p prefix note)
          collect (subseq note (length prefix))))

(defun check-notes (form notes)
  "Evaluate FORM and return what it does otherwise than NOTES say, or NIL."
  (multiple-value-bind (result printed warned) (outcome form)
    (let ((values (said ";; =>" notes))
          (signals (said ";; signals" notes))
          (prints (said ";; prints:" notes)))
      (cond ((and signals (not (typep result (read-from-string (first signals)))))
             (format nil "signals ~A, or nothing" result))
            ((and (not signals) (typep result 'condition))
             (format nil "signals ~A" result))
            ((and values (string/= (squeeze (format nil "~{~A~}" values)) (squeeze result)))
             (format nil "returns ~A" result))
            ((string/= (squeeze (format nil "~{~A~}" prints)) (squeeze printed))
             (format nil "prints ~A" printed))
            ((and notes (not signals) (not (eq warned (and (said ";; warns" notes) t))))
             "warns, or doesn't")))))

(defun check-block (block)
  "Check the examples in BLOCK, a list of lines.  Return how many forms there
are and a list of what is wrong."
  (let ((count 0) (wrong '()))
    (loop while block
          do (let* ((code (loop while (and block (not (note-p (first block))))
                                collect (pop block)))
                    (notes (loop while (and block (note-p (first block)))
                                 collect (pop block)))
                    (text (format nil "~{~A~%~}" code))
                    (position 0))
               (loop
                 (multiple-value-bind (form next)
                     (read-from-string text nil '%end :start position)
                   (when (eq form '%end) (return))
                   (setf position next)
                   (let* ((last (eq '%end (read-from-string text nil '%end :start next)))
                          (problem (check-notes form (and last notes))))
                     (incf count)
                     (when problem
                       (push (let ((*print-pretty* nil))
                               (format nil "~S ~A" form problem))
                             wrong)))))))
    (values count (nreverse wrong))))

(defun check-page (file)
  "Check the examples in FILE, in a fresh package of its own.  Return how many
are wrong."
  (let* ((name (format nil "DOCS-~:@(~A~)" (pathname-name file)))
         (*package* (progn (when (find-package name) (delete-package name))
                           (make-package name :use '(#:cl #:qgame))))
         (total 0)
         (failures 0))
    (dolist (block (lisp-blocks file))
      (unless (some (lambda (line) (search "ql:quickload" line)) block)
        (multiple-value-bind (count wrong) (check-block block)
          (incf total count)
          (incf failures (length wrong))
          (format t "~{~&  WRONG: ~A~%~}" wrong))))
    (dolist (line (stray-pipes file))
      (incf failures)
      (format t "~&  WRONG: a pipe outside a table: ~A~%" line))
    (format t "~&~A: ~D forms, ~D wrong~%" (file-namestring file) total failures)
    failures))

(let ((failures (loop for file in (sort (directory (merge-pathnames "docs/*.md" (uiop:getcwd)))
                                        #'string< :key #'namestring)
                      sum (check-page file))))
  (finish-output)
  (uiop:quit (if (zerop failures) 0 1)))
