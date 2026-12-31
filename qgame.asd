;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: QGAME; Base: 10 -*- file: qgame.asd

;;;; Copyright (c) 2013-2026 "the Phoeron" Colin J.E. Lupton <//thephoeron.com>
;;;; See LICENSE for additional information.

(in-package :cl-user)

(defpackage qgame-asd
    (:use :cl :asdf)
    (:export #:*qgame-version*))

(in-package :qgame-asd)

(defparameter *qgame-version* "1.3.1")

(defsystem qgame
    :version #.*qgame-version*
    :author "Lee Spector <lspector@hampshire.edu>"
    :maintainer "\"the Phoeron\" Colin J.E. Lupton <sysop@thephoeron.com>"
    :license "MIT"
    :description "QGAME: Quantum Gate and Measurement Emulator, a quantum computer simulator in Common Lisp"
    :serial t
    :components ((:file "packages")
                 (:file "qgame")
                 (:file "gate-compression"))
    :in-order-to ((test-op (test-op "qgame/test"))))

(defsystem qgame/test
    :version #.*qgame-version*
    :author "Claude (Anthropic)"
    :maintainer "\"the Phoeron\" Colin J.E. Lupton <sysop@thephoeron.com>"
    :license "MIT"
    :description "The tests of QGAME, for cl-falsify."
    :depends-on (:qgame :cl-falsify)
    :serial t
    :components ((:module "test"
                  :serial t
                  :components ((:file "package")
                               (:file "suite")
                               (:file "api")
                               (:file "gates")
                               (:file "oracles")
                               (:file "branching")
                               (:file "names")
                               (:file "algorithms")
                               (:file "compression"))))
    :perform (test-op (op c)
               (uiop:symbol-call '#:cl-falsify '#:test-system "QGAME/TEST:ALL")))

;; EOF
