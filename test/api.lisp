;;;; test/api.lisp -- the package, the system and the documentation.

;;;; Copyright (c) 2026, the QGAME Authors.  MIT License; see LICENSE.

(in-package #:qgame/test)

(defparameter *exports*
  '("*QGAME-VERSION*" "QUANTUM-SYSTEM" "RUN-QSYS" "EXECUTE-QUANTUM-PROGRAM"
    "TEST-QUANTUM-PROGRAM")
  "The names of the symbols that QGAME 1.3.0 exports.")

(deftest exports-are-the-published-api
    (:suite api :claim "QGAME exports exactly the five symbols of 1.3.0")
  (let ((external '()))
    (do-external-symbols (symbol '#:qgame)
      (push (symbol-name symbol) external))
    (expect-equal (sort (copy-list *exports*) #'string<)
                  (sort external #'string<))))

(deftest exports-are-defined
    (:suite api :claim "each export names a class, a function or a bound variable, as published")
  (expect (find-class 'quantum-system nil))
  (expect (fboundp 'run-qsys))
  (expect (fboundp 'execute-quantum-program))
  (expect (fboundp 'test-quantum-program))
  (expect (stringp *qgame-version*)))

(deftest version-matches-the-system
    (:suite api :claim "*QGAME-VERSION* is the system's version, and a SemVer 2 version")
  (expect-equal (asdf:component-version (asdf:find-system "qgame")) *qgame-version*
                :test #'string=)
  (let ((dots (loop for c across *qgame-version* count (char= c #\.))))
    (expect (= 2 dots))
    (expect (every (lambda (c) (or (digit-char-p c) (char= c #\.))) *qgame-version*))))

(deftest depends-on-nothing
    (:suite api :claim "the system QGAME depends on no other system")
  (expect-equal '() (asdf:system-depends-on (asdf:find-system "qgame"))))

;;; An implementation may discard docstrings, so that internal definitions are
;;; checked on SBCL only.

(defun undocumented (symbol)
  "What SYMBOL names in QGAME that should have a docstring and has none."
  (append (when (and (fboundp symbol)
                     (not (typep (fdefinition symbol) 'generic-function))
                     (null (documentation symbol 'function)))
            (list (list symbol 'function)))
          (when (and (boundp symbol)
                     (null (documentation symbol 'variable)))
            (list (list symbol 'variable)))
          (when (and (find-class symbol nil)
                     (null (documentation symbol 'type)))
            (list (list symbol 'type)))))

(deftest everything-is-documented
    (:suite api :claim "every function, variable and class of QGAME has a docstring")
  (let ((missing '()))
    (do-external-symbols (symbol '#:qgame)
      (setf missing (append (undocumented symbol) missing)))
    #+sbcl
    (do-symbols (symbol '#:qgame)
      (when (eq (symbol-package symbol) (find-package '#:qgame))
        (setf missing (union (undocumented symbol) missing :test #'equal))))
    (expect-equal '() missing)))

#+sbcl
(deftest slots-are-documented
    (:suite api :claim "every slot of QUANTUM-SYSTEM has documentation")
  (let ((class (find-class 'quantum-system)))
    (sb-mop:finalize-inheritance class)
    (expect-equal '()
                  (loop for slot in (sb-mop:class-direct-slots class)
                        unless (documentation slot t)
                          collect (sb-mop:slot-definition-name slot)))))
