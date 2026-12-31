;;;; test/package.lisp

;;;; Copyright (c) 2026, the QGAME Authors.  MIT License; see LICENSE.

;;; The tests write quantum programs with QGAME's own symbols, so the names of
;;; the instructions are imported from QGAME.  Everything else of QGAME's that
;;; a test reaches is written with QGAME::.

(defpackage #:qgame/test
  (:use #:cl #:cl-falsify #:qgame)
  (:import-from #:qgame
                #:qnot #:cnot #:srn #:nand #:hadamard #:u-theta #:cphase-old
                #:cphase #:u2 #:swap #:oracle #:limited-oracle #:oracle-tt
                #:measure #:end #:halt #:printamps #:insp #:matrix-gate
                #:compressed #:too-deep)
  (:export #:all))
