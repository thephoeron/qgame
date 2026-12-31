;;;; test/tools/coverage.lisp

;;;; Copyright (c) 2026, the QGAME Authors.
;;;; Released under the MIT License. See qgame/LICENSE for more information.

;;;; Branch coverage of QGAME under its tests, on SBCL with sb-cover. From the
;;;; root of the repository:
;;;;   sbcl --non-interactive --no-userinit --load test/tools/coverage.lisp
;;;; writes an HTML report to coverage/ and prints the totals of each file.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(require :sb-cover)
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "cl-falsify" :silent t)
(declaim (optimize sb-cover:store-coverage-data))
(asdf:load-system "qgame" :force (quote ("qgame")))
(declaim (optimize (sb-cover:store-coverage-data 0)))
(ql:quickload "qgame/test" :silent t)
(let ((report (cl-falsify:run (find-symbol "ALL" "QGAME/TEST") :seed 20261231)))
  (declare (ignorable report))
  (sb-cover:report (merge-pathnames "coverage/" (uiop:getcwd))))

(defun cl-user::cells (line)
  "The texts between the tags of LINE, a row of the index that sb-cover writes."
  (loop with start = 0
        for open = (position #\< line :start start)
        while open
        for text = (string-trim " " (subseq line start open))
        when (plusp (length text)) collect text
        do (setf start (1+ (or (position #\> line :start open) (1- (length line)))))))

(format t "~&file, expressions covered, of, percent, branches covered, of, percent~%")
(with-open-file (in (merge-pathnames "coverage/cover-index.html" (uiop:getcwd)))
  (loop for line = (read-line in nil)
        while line
        do (loop for start = (search "<tr class='" line) then (search "<tr class='" line :start2 end)
                 while start
                 for end = (or (search "</tr>" line :start2 start) (length line))
                 for cells = (cl-user::cells (subseq line start end))
                 when (= 7 (length cells)) do (format t "~&~{~A~^  ~}~%" cells))))
(uiop:quit 0)
