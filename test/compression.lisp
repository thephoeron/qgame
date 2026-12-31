;;;; test/compression.lisp -- MATRIX-GATE, gate compression and the unitarity check.

;;;; Copyright (c) 2026, the QGAME Authors.  MIT License; see LICENSE.

(in-package #:qgame/test)

(defun full-matrix (form n)
  "The 2^N by 2^N matrix of the gate FORM on N qubits, column by column from
the published definition."
  (let* ((size (expt 2 n))
         (matrix (make-array (list size size))))
    (dotimes (j size matrix)
      (let ((column (reference-apply (reference-matrix form) (form-qubits form) (basis-state n j))))
        (dotimes (i size)
          (setf (aref matrix i j) (aref column i)))))))

(defun matrix-close-p (a b &optional (tolerance *tolerance*))
  "True when the square matrices A and B are elementwise within TOLERANCE."
  (and (equal (array-dimensions a) (array-dimensions b))
       (dotimes (i (array-total-size a) t)
         (unless (close-p (row-major-aref a i) (row-major-aref b i) tolerance)
           (return nil)))))

(deftest check-unitarity-measures-the-error
    (:suite compression :claim "CHECK-UNITARITY gives 0 for unitary matrices and the summed error of M M* against I otherwise")
  (expect (= 0 (qgame::check-unitarity #2A((1 0) (0 1)))))
  (expect (close-p 0 (qgame::check-unitarity (reference-matrix '(hadamard 0)))))
  (expect (close-p 0 (qgame::check-unitarity (reference-matrix '(u2 0 0.1d0 0.2d0 0.3d0 0.4d0)))))
  ;; M = ((1 1) (0 1)): M M* = ((2 1) (1 1)), which differs from I by 1 + 1 + 1.
  (expect (= 3 (qgame::check-unitarity #2A((1 1) (0 1)))))
  (expect (= 1 (qgame::check-unitarity #2A((0 0) (0 1))))))

(deftest expanded-gates-agree-with-their-definitions
    (:suite compression :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "EXPAND-GATE-FORM gives the full matrix of any gate on any qubits, as its published matrix does")
  (with-factors ((n (integers 1 4)))
    (let ((form (draw (make-generator (lambda (prng) (draw-gate prng n)) "a gate")))
          (qgame::*number-of-qubits* n))
      (expect (matrix-close-p (full-matrix form n) (qgame::expand-gate-form form)) (said form)))))

(deftest compressed-programs-run-the-same
    (:suite compression :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "a circuit compressed into MATRIX-GATE forms leaves the same amplitudes as the circuit itself")
  (with-factors ((c (circuit :max-qubits 3 :max-gates 6)))
    (destructuring-bind (n gates) c
      (let* ((compressed (let ((qgame::*number-of-qubits* n))
                           (qgame::thoroughly-compress-gates gates)))
             (expected (final-amplitudes gates n))
             (actual (final-amplitudes compressed n)))
        (expect (vector-close-p expected actual 1d-10) (said gates))))))

(deftest compression-keeps-what-it-cannot-compress
    (:suite compression :claim "COMPRESS-GATES leaves single gates and the forms that aren't gates as they are, in place")
  (let ((qgame::*number-of-qubits* 2))
    (expect-equal '((hadamard 0)) (qgame::compress-gates '((hadamard 0))))
    (let ((program '((hadamard 0) (measure 0) (end) (oracle oracle-tt 1) (end)
                     (limited-oracle 1 oracle-tt 1) (halt))))
      (expect-equal program (qgame::compress-gates program)))
    (let ((compressed (qgame::compress-gates '((hadamard 0) (hadamard 1) (measure 0) (qnot 1)))))
      (expect (= 3 (length compressed)))
      (expect (eq 'matrix-gate (first (first compressed))))
      (expect-equal '((hadamard 0) (hadamard 1)) (third (first compressed)))
      (expect-equal '((measure 0) (qnot 1)) (rest compressed)))))

(deftest thorough-compression-takes-single-gates
    (:suite compression :claim "THOROUGHLY-COMPRESS-GATES turns even a single gate into a MATRIX-GATE form")
  (let ((qgame::*number-of-qubits* 1))
    (let ((compressed (qgame::thoroughly-compress-gates '((hadamard 0) (measure 0) (qnot 0)))))
      (expect (= 3 (length compressed)))
      (expect (eq 'matrix-gate (first (first compressed))))
      (expect-equal '(measure 0) (second compressed))
      (expect (eq 'matrix-gate (first (third compressed)))))))

(deftest every-gate-compresses
    (:suite compression :claim "every gate of QGAME can be compressed, NAND and CPHASE-OLD included")
  (let ((qgame::*number-of-qubits* 3))
    (dolist (form '((qnot 0) (cnot 0 1) (srn 1) (nand 0 1 2) (hadamard 2) (u-theta 0 0.5d0)
                    (cphase 0 1 0.5d0) (cphase-old 0 1 0.5d0) (u2 0 0.1d0 0.2d0 0.3d0 0.4d0)
                    (swap 0 2)))
      (expect (matrix-close-p (full-matrix form 3) (qgame::expand-gate-form form)) (said form)))))

(deftest printing-and-inspecting-are-not-compressed
    (:suite compression :claim "PRINTAMPS and INSP stay where they are in a compressed program")
  (let ((qgame::*number-of-qubits* 1))
    (let ((compressed (qgame::compress-gates '((hadamard 0) (hadamard 0) (printamps) (insp) (qnot 0)))))
      (expect-equal '((printamps) (insp) (qnot 0)) (rest compressed)))))

(deftest non-unitary-results-are-refused
    (:suite compression :claim "a sequence whose product isn't unitary to 1e-10 is left uncompressed")
  (let* ((qgame::*number-of-qubits* 1)
         (sequence (list (list 'matrix-gate #2A((1 1) (0 1)) '()) '(hadamard 0))))
    (expect-equal sequence (qgame::compress-gates sequence))
    (expect-equal sequence (qgame::thoroughly-compress-gates sequence))))

(deftest deep-sequences-are-left-alone
    (:suite compression :claim "sequences deeper than *MAX-DEPTH-FOR-COMPRESSION* are left as they are")
  (let ((qgame::*number-of-qubits* 1)
        (qgame::*max-depth-for-compression* 1))
    (expect-equal '((hadamard 0) (qnot 0)) (qgame::compress-gates '((hadamard 0) (qnot 0))))
    (expect-equal '((hadamard 0)) (qgame::thoroughly-compress-gates '((hadamard 0))))))

(deftest histories-hide-matrices
    (:suite compression :claim "PROCESS-FOR-HISTORY puts (COMPRESSED history) in place of each MATRIX-GATE form, or gives TOO-DEEP")
  (expect-equal '((hadamard 0) (compressed ((qnot 0))))
                (qgame::process-for-history (list '(hadamard 0) (list 'matrix-gate #2A((0 1) (1 0)) '((qnot 0))))))
  (let ((qgame::*max-depth-for-history* 1))
    (expect (eq 'too-deep (qgame::process-for-history '((hadamard 0)))))))

(deftest max-depth-counts-nesting
    (:suite compression :claim "MAX-DEPTH is 0 for an atom and one more than its deepest element for a list")
  (expect (= 0 (qgame::max-depth 'hadamard)))
  (expect (= 0 (qgame::max-depth #2A((1 0) (0 1)))))
  (expect (= 1 (qgame::max-depth '(hadamard 0))))
  (expect (= 2 (qgame::max-depth '((hadamard 0) (qnot 1)))))
  (expect (= 3 (qgame::max-depth '((a (b))))))
  (expect (= 2 (qgame::max-depth '((matrix-gate x ()))))))

(deftest matrix-gate-applies-to-the-whole-system
    (:suite compression :claim "a MATRIX-GATE form applies its full matrix to all the qubits of the system that runs it")
  ;; NOT on qubit 1 of 2 qubits, as a full matrix: |q1 q0> -> |(1-q1) q0>.
  (let ((matrix (full-matrix '(qnot 1) 2)))
    (expect (vector-close-p (basis-state 2 2)
                            (final-amplitudes (list (list 'matrix-gate matrix '((qnot 1)))) 2) 0))))

(deftest bound-all-qubits-are-used
    (:suite compression :claim "a MATRIX-GATE form uses *ALL-QUBITS* when a program has bound it, as Spector's original did")
  (let ((matrix (full-matrix '(qnot 1) 2))
        (qgame::*all-qubits* '(0 1)))
    (expect (vector-close-p (basis-state 2 2)
                            (final-amplitudes (list (list 'matrix-gate matrix '((qnot 1)))) 2) 0)))
  ;; Bound to the qubits in the other order, the same matrix acts on qubit 0.
  (let ((matrix (full-matrix '(qnot 1) 2))
        (qgame::*all-qubits* '(1 0)))
    (expect (vector-close-p (basis-state 2 1)
                            (final-amplitudes (list (list 'matrix-gate matrix '((qnot 1)))) 2) 0))))

(deftest unknown-forms-are-not-compressed
    (:suite compression :claim "compressing a form that QGAME doesn't know signals an error that names the form")
  (let ((qgame::*number-of-qubits* 1))
    (expect-signals error (qgame::compress-gates '((hadamard 0) (no-such-gate 0))))
    (expect (search "NO-SUCH-GATE"
                    (handler-case (progn (qgame::compress-gates '((hadamard 0) (no-such-gate 0))) "")
                      (error (condition) (princ-to-string condition)))))))
