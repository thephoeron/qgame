;;;; test/names.lisp -- programs written with symbols of any package.

;;;; Copyright (c) 2026, the QGAME Authors.  MIT License; see LICENSE.

(in-package #:qgame/test)

;;; Lee Spector's QGAME had no package, so its programs were written in
;;; CL-USER.  A program's instructions now match QGAME's by name, unless a
;;; symbol has a function of its own, which it then keeps calling.

(defparameter *elsewhere*
  (or (find-package '#:qgame/test-elsewhere)
      (make-package '#:qgame/test-elsewhere :use '()))
  "A package that uses nothing, where the tests write programs.")

(defun elsewhere (form)
  "FORM with each of QGAME's symbols replaced by the symbol of the same name
in *ELSEWHERE*."
  (cond ((and (symbolp form) form (eq (symbol-package form) (find-package '#:qgame)))
         (intern (symbol-name form) *elsewhere*))
        ((consp form) (cons (elsewhere (car form)) (elsewhere (cdr form))))
        (t form)))

(defun same-systems-p (a b)
  "True when the lists of quantum systems A and B hold the same amplitudes,
probabilities, oracle counts and measurement results, in the same order."
  (and (= (length a) (length b))
       (every (lambda (x y)
                (and (vector-close-p (qgame::amplitudes x) (qgame::amplitudes y) 0)
                     (= (qgame::prior-probability x) (qgame::prior-probability y))
                     (= (qgame::oracle-count x) (qgame::oracle-count y))
                     (equal (mapcar (lambda (m) (list (first m) (third m)))
                                    (qgame::measurement-history x))
                            (mapcar (lambda (m) (list (first m) (third m)))
                                    (qgame::measurement-history y)))))
              a b)))

(deftest programs-run-from-any-package
    (:suite names :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "a program written with another package's symbols runs exactly as the same program in QGAME's")
  (with-factors ((m (measured-circuit)) (halting (booleans)))
    (destructuring-bind (n gates measured program) m
      (declare (ignore gates measured))
      (let ((program (if halting
                         (append program (list '(halt) '(qnot 0)))
                         program)))
        (expect (same-systems-p (run-program program n)
                                (run-program (elsewhere program) n))
                (said program))))))

(deftest oracle-tables-from-any-package
    (:suite names :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "ORACLE-TT of another package is replaced by the oracle's truth table, in ORACLE and LIMITED-ORACLE forms")
  (with-factors ((x (integers 0 3)) (table (truth-table 2)))
    (let ((program `((qnot 2) ,@(when (logbitp 1 x) '((qnot 2))) ,@(when (logbitp 0 x) '((qnot 1)))
                     (oracle oracle-tt 2 1 0) (limited-oracle 2 oracle-tt 2 1 0) (oracle oracle-tt 2 1 0))))
      (expect (same-systems-p (run-program program 3 table)
                              (run-program (elsewhere program) 3 table))
              (said (list program table))))))

(defvar *seen* '()
  "What the gates defined in *ELSEWHERE* were given, newest first.")

(deftest own-functions-are-kept
    (:suite names :claim "a symbol of another package that has a function of its own still calls that function, given its arguments as they are")
  (let ((gate (intern "QNOT" *elsewhere*))
        (marker (intern "ORACLE-TT" *elsewhere*)))
    (unwind-protect
         (progn
           (setf (fdefinition gate) (lambda (qsys &rest arguments)
                                      (push arguments *seen*)
                                      qsys)
                 *seen* '())
           (let ((systems (run-program (list (list gate 0) (list gate marker)) 1 '(1))))
             ;; the state is untouched, and the marker reaches the function unreplaced
             (expect (vector-close-p (basis-state 1 0) (qgame::amplitudes (first systems)) 0))
             (expect-equal (list (list marker) (list 0)) *seen*)))
      (fmakunbound gate))))

(deftest branches-are-cut-from-any-package
    (:suite names :claim "MEASURE and END of another package cut branches as QGAME's do")
  (dolist (program (list *p1* *p2* *p4*))
    (expect-equal (elsewhere (qgame::without-if-branch program))
                  (qgame::without-if-branch (elsewhere program)))
    (expect-equal (elsewhere (qgame::without-else-branch program))
                  (qgame::without-else-branch (elsewhere program)))))

(deftest compression-from-any-package
    (:suite names :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "a program of another package's symbols compresses to the same matrices, and its uncompressible forms stay in place")
  (with-factors ((c (circuit :max-qubits 3 :max-gates 5)))
    (destructuring-bind (n gates) c
      (let* ((program (append gates '((measure 0) (printamps) (end) (halt)) gates))
             (ours (let ((qgame::*number-of-qubits* n)) (qgame::compress-gates program)))
             (theirs (let ((qgame::*number-of-qubits* n)) (qgame::compress-gates (elsewhere program)))))
        (expect (= (length ours) (length theirs)))
        (loop for a in ours
              for b in theirs
              do (if (eq 'matrix-gate (first a))
                     (expect (and (eq 'matrix-gate (first b))
                                  (equalp (second a) (second b))
                                  (equal (elsewhere (third a)) (third b)))
                             (said a))
                     (expect (equal (elsewhere a) b) (said a))))))))

(deftest function-objects-are-gates
    (:suite names :claim "a function object at the head of a program form is called as a gate, as before")
  (let ((systems (run-program (list (list #'hadamard 0)) 1)))
    (expect (vector-close-p (vector *r* *r*) (qgame::amplitudes (first systems))))))

(deftest atoms-are-no-instructions
    (:suite names :claim "an element of a program that isn't a list is never taken for END or MEASURE")
  (expect (= 2 (qgame::distance-to-next-unmatched-end '(end (end)))))
  (expect (not (qgame::%instruction-p 'end 'end))))
