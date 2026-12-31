;;;; test/gates.lisp -- the gates, their matrices, and the order of qubits.

;;;; Copyright (c) 2026, the QGAME Authors.  MIT License; see LICENSE.

(in-package #:qgame/test)

(deftest starts-in-the-zero-state
    (:suite gates :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "a new quantum system of N qubits has 2^N amplitudes, 1 for |0...0> and 0 for the rest, and history of nothing")
  (with-factors ((n (integers 1 8)))
    (let ((qsys (fresh-system n)))
      (expect-equal (expt 2 n) (length (qgame::amplitudes qsys)))
      (expect (vector-close-p (basis-state n 0) (qgame::amplitudes qsys) 0))
      (expect-equal (loop for q below n collect q) (qgame::qubit-numbers qsys))
      (expect (= 1 (qgame::prior-probability qsys)))
      (expect (= 0 (qgame::oracle-count qsys)))
      (expect (null (qgame::measurement-history qsys)))
      (expect (null (qgame::instruction-history qsys))))))

(deftest gates-on-basis-states
    (:suite gates :claim "each fixed gate maps each basis state to the column of its published matrix")
  ;; Hadamard: |0> -> (|0>+|1>)/sqrt 2, |1> -> (|0>-|1>)/sqrt 2.
  (expect (vector-close-p (vector *r* *r*) (final-amplitudes '((hadamard 0)) 1)))
  (expect (vector-close-p (vector *r* (- *r*))
                          (qgame::amplitudes (hadamard (fresh-system 1 (basis-state 1 1)) 0))))
  ;; NOT and square root of NOT.
  (expect (vector-close-p (vector 0 1) (final-amplitudes '((qnot 0)) 1)))
  (expect (vector-close-p (vector *r* *r*) (final-amplitudes '((srn 0)) 1)))
  (expect (vector-close-p (vector 0 1) (final-amplitudes '((srn 0) (srn 0)) 1)))
  ;; Controlled NOT, control first: |c t>, written as the index c*2 + t when c is qubit 1.
  (loop for (in out) in '((0 0) (1 1) (2 3) (3 2))
        do (expect-equal out
                         (position-if (lambda (a) (close-p a 1))
                                      (qgame::amplitudes (cnot (fresh-system 2 (basis-state 2 in)) 1 0)))))
  ;; Swap exchanges the two qubits' values.
  (loop for (in out) in '((0 0) (1 2) (2 1) (3 3))
        do (expect-equal out
                         (position-if (lambda (a) (close-p a 1))
                                      (qgame::amplitudes (swap (fresh-system 2 (basis-state 2 in)) 0 1)))))
  ;; NAND: the output qubit is flipped unless both inputs are 1.
  (dotimes (in 8)
    (let* ((a (if (logbitp 2 in) 1 0)) (b (if (logbitp 1 in) 1 0)) (out (if (logbitp 0 in) 1 0))
           (expected (+ (* 4 a) (* 2 b) (logxor out (if (= 1 a b) 0 1)))))
      (expect-equal expected
                    (position-if (lambda (x) (close-p x 1))
                                 (qgame::amplitudes (nand (fresh-system 3 (basis-state 3 in)) 2 1 0)))))))

(deftest parametrized-gates-on-basis-states
    (:suite gates :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "U-THETA, CPHASE, CPHASE-OLD and U2 give the columns of their documented matrices")
  (with-factors ((theta *angle*) (alpha *angle*) (phi *angle*) (psi *angle*))
    (expect (vector-close-p (vector (cos theta) (- (sin theta)))
                            (final-amplitudes `((u-theta 0 ,theta)) 1)))
    (expect (vector-close-p (vector 0 0 0 (exp (* *i* alpha)))
                            (qgame::amplitudes (cphase (fresh-system 2 (basis-state 2 3)) 1 0 alpha))))
    (expect (vector-close-p (vector 0 0 (exp (* *i* alpha)) 0)
                            (qgame::amplitudes (cphase-old (fresh-system 2 (basis-state 2 3)) 1 0 alpha))))
    (expect (vector-close-p (vector 0 0 0 (exp (- (* *i* alpha))))
                            (qgame::amplitudes (cphase-old (fresh-system 2 (basis-state 2 2)) 1 0 alpha))))
    (expect (vector-close-p (vector (* (exp (* *i* (+ (- phi) (- psi) alpha))) (cos theta))
                                    (* (exp (* *i* (+ phi (- psi) alpha))) (sin theta)))
                            (final-amplitudes `((u2 0 ,phi ,theta ,psi ,alpha)) 1)))))

(deftest qubit-k-is-bit-k
    (:suite gates :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "NOT on qubit K of the zero state gives the basis state 2^K")
  (with-factors ((n (integers 1 8)))
    (let ((k (draw (integers 0 (1- n)))))
      (expect (vector-close-p (basis-state n (expt 2 k))
                              (final-amplitudes `((qnot ,k)) n) 0)))))

(deftest gates-agree-with-their-definitions
    (:suite gates :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "on any state, every gate on any qubits gives what its published matrix gives, the first qubit named being the most significant")
  (with-factors ((n (integers 1 4)))
    (let* ((amplitudes (draw (state-of n)))
           (form (draw (make-generator (lambda (prng) (draw-gate prng n)) "a gate")))
           (expected (reference-apply (reference-matrix form) (form-qubits form) amplitudes))
           (actual (qgame::amplitudes (apply-form (fresh-system n (copy-seq amplitudes)) form))))
      (expect (vector-close-p expected actual) (said form)))))

(deftest gates-keep-the-norm
    (:suite gates :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "a circuit without measurement leaves the squared amplitudes summing to 1")
  (with-factors ((c (circuit)))
    (destructuring-bind (n gates) c
      (expect (close-p 1 (norm-squared (final-amplitudes gates n)) 1d-10)))))

(deftest self-inverse-gates-undo-themselves
    (:suite gates :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "NOT, Hadamard, controlled NOT, swap and NAND applied twice give back any state")
  (with-factors ((n (integers 3 4)))
    (let* ((amplitudes (draw (state-of n)))
           (form (draw (make-generator
                        (lambda (prng)
                          (let ((name (nth (prng-below prng 5) '(qnot hadamard cnot swap nand))))
                            (list* name (distinct-qubits prng (ecase name
                                                                ((qnot hadamard) 1)
                                                                ((cnot swap) 2)
                                                                (nand 3))
                                                         n))))
                        "a self-inverse gate")))
           (qsys (fresh-system n (copy-seq amplitudes))))
      (apply-form qsys form)
      (apply-form qsys form)
      (expect (vector-close-p amplitudes (qgame::amplitudes qsys)) (said form)))))

(deftest gates-return-the-system
    (:suite gates :claim "every gate function returns the quantum system it was given, changed in place")
  (let ((qsys (fresh-system 3)))
    (dolist (form '((qnot 0) (cnot 0 1) (srn 1) (nand 0 1 2) (hadamard 2) (u-theta 0 0.5d0)
                    (cphase 0 1 0.5d0) (cphase-old 0 1 0.5d0) (u2 0 0.1d0 0.2d0 0.3d0 0.4d0)
                    (swap 0 2) (printamps) (end)))
      (expect (eq qsys (let ((*standard-output* (make-broadcast-stream)))
                         (apply-form qsys form)))
              (said form)))))

(deftest printamps-prints-the-amplitudes
    (:suite gates :claim "PRINTAMPS prints the vector of amplitudes and leaves them as they were")
  (let* ((qsys (fresh-system 1))
         (text (with-output-to-string (*standard-output*)
                 (printamps qsys))))
    (expect (search "#(" text))
    (expect (vector-close-p (basis-state 1 0) (qgame::amplitudes qsys) 0))))
