;;;; test/tools/deliberate-breaks.lisp

;;;; Copyright (c) 2026, the QGAME Authors.
;;;; Released under the MIT License. See qgame/LICENSE for more information.

;;;; Shows that the tests can fail. From the root of the repository, on SBCL:
;;;;   sbcl --non-interactive --no-userinit --load test/tools/deliberate-breaks.lisp
;;;; For each fault in breaks.sexp it copies the repository, puts the fault into the
;;;; copy by replacing one piece of text, and runs all the tests on the copy in an
;;;; SBCL of its own. Every test named with the fault has to be falsified there. When
;;;; none is named, some test has to be, or the run has to stop before its end. A last copy, without a fault,
;;;; has to pass, and every test has to be named with some fault. The script exits
;;;; with 1 otherwise. The sources are never changed.
;;;; To run a part, set BREAKS_PART to 1/4, 2/4 and so on.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "qgame/test" :silent t)

(defpackage #:qgame-breaks
  (:use #:cl))

(in-package #:qgame-breaks)

(defparameter *root* (uiop:getcwd)
  "The root of the repository.")

(defparameter *breaks*
  (with-open-file (in (merge-pathnames "test/tools/breaks.sexp" *root*)
                      :external-format :utf-8)
    (let ((*read-eval* nil))
      (read in)))
  "A list of (DESCRIPTION FILE OLD NEW . TESTS), each a string.")

(defparameter *child*
  "(load (merge-pathnames \"quicklisp/setup.lisp\" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload \"cl-falsify\" :silent t)
(handler-bind ((warning (function muffle-warning)))
  (asdf:load-system \"qgame/test\"))
(dolist (name (list ~{~S~^ ~}))
  (let ((report (sb-ext:with-timeout 60
                  (cl-falsify:run (find-symbol name '#:qgame/test)
                                  :seed 20261231 :print nil))))
    (unless (cl-falsify:report-passed-p report)
      (format t \"~~&FALSIFIED ~~A~~%\" name))))
(format t \"~~&FINISHED~~%\")
(uiop:quit 0)"
  "A format string for what a child does: run the tests it names, and print
those that are falsified.")

(defun text-of (file)
  "The text of FILE, with LF alone at the end of each line."
  (with-open-file (in file :external-format :utf-8)
    (with-output-to-string (out)
      (loop for line = (read-line in nil)
            while line
            do (write-line (string-right-trim '(#\Return) line) out)))))

(defun write-text (text file)
  "Write TEXT to FILE."
  (with-open-file (out (ensure-directories-exist file)
                       :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out)))

(defun with-fault (text old new)
  "TEXT with NEW in place of OLD, which it has to hold exactly once."
  (let ((at (search old text)))
    (cond ((null at) (error "the file doesn't hold ~S" old))
          ((search old text :start2 (1+ at)) (error "the file holds ~S more than once" old))
          (t (concatenate 'string (subseq text 0 at) new (subseq text (+ at (length old))))))))

(defun copy-repository (directory file old new)
  "Copy the sources and tests to DIRECTORY, with the fault in FILE."
  (dolist (source (append (list (merge-pathnames "qgame.asd" *root*))
                          (directory (merge-pathnames "*.lisp" *root*))
                          (directory (merge-pathnames "test/*.lisp" *root*))))
    (let ((name (enough-namestring source (truename *root*))))
      (write-text (if (equal name file)
                      (with-fault (text-of source) old new)
                      (text-of source))
                  (merge-pathnames name directory)))))

(defun falsified (names &optional file old new)
  "The tests among NAMES that are falsified with the fault, and whether the
child finished."
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "qgame-break-~36R/" (random (expt 36 8)
                                                                            (make-random-state t)))
                                     (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (copy-repository directory file old new)
           (write-text (format nil *child* names) (merge-pathnames "child.lisp" directory))
           (let ((output (with-output-to-string (out)
                           (uiop:run-program
                            (list "env"
                                  (format nil "XDG_CACHE_HOME=~A"
                                          (uiop:native-namestring
                                           (merge-pathnames "cache/" directory)))
                                  "timeout" "150"
                                  (uiop:native-namestring sb-ext:*runtime-pathname*)
                                  "--non-interactive"
                                  "--no-userinit" "--load" "child.lisp")
                            :directory directory :output out :error-output nil
                            :ignore-error-status t))))
             (with-input-from-string (in output)
               (loop for line = (read-line in nil)
                     while line
                     when (eql 0 (search "FALSIFIED " line)) collect (subseq line 10) into found
                       when (string= line "FINISHED") do (return (values found t))
                         finally (return (values found nil))))))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun part-of (list)
  "The part of LIST that BREAKS_PART asks for."
  (let ((part (uiop:getenv "BREAKS_PART")))
    (if (and part (plusp (length part)))
        (let ((k (parse-integer part :junk-allowed t))
              (n (parse-integer part :start (1+ (position #\/ part)))))
          (loop for item in list
                for i from 0
                when (= (mod i n) (1- k)) collect item))
        list)))

(defun all-tests ()
  "The names of the tests of QGAME."
  (mapcar (lambda (test) (symbol-name (cl-falsify:test-name test)))
          (cl-falsify:list-tests 'qgame/test:all)))

(let ((missed 0) (breaks (part-of *breaks*)))
  (flet ((miss (format &rest arguments)
           (incf missed)
           (format t "~&~?~%" format arguments)
           (finish-output)))
    (loop for (description file old new . tests) in breaks
          do (handler-case
                 (multiple-value-bind (found finished) (falsified (or tests (all-tests)) file old new)
                   (let ((quiet (set-difference tests found :test #'string=)))
                     (cond ((and (null tests) finished (null found))
                            (miss "NOT FOUND: ~A" description))
                           ((and tests (not finished))
                            (miss "STOPPED before the end: ~A" description))
                           (quiet
                            (miss "NOT FOUND by ~{~A~^, ~}: ~A" quiet description))
                           (t (format t "~&found by ~:[the run, which it stops~;~:*~{~A~^, ~}~]: ~A~%"
                                      (and finished found) description)
                              (finish-output)))))
               (error (condition) (miss "BROKEN ENTRY ~A: ~A" description condition))))
    (multiple-value-bind (found finished) (falsified (all-tests))
      (when (or found (not finished))
        (miss "The sources without a fault don't pass: ~{~A~^, ~}" found)))
    (dolist (name (set-difference (all-tests) (mapcan (lambda (break) (copy-list (nthcdr 4 break)))
                                                      *breaks*)
                                  :test #'string=))
      (miss "No fault is aimed at ~A" name))
    (format t "~&~D faults, ~D problems.~%" (length breaks) missed)
    (uiop:quit (if (zerop missed) 0 1))))
