;;;; test/algorithms.lisp -- whole quantum algorithms whose results are known.

;;;; Copyright (c) 2026, the QGAME Authors.  MIT License; see LICENSE.

(in-package #:qgame/test)

(deftest bell-state
    (:suite algorithms :claim "Hadamard on qubit 0, then controlled NOT from 0 to 1, gives (|00> + |11>)/sqrt 2")
  (expect (vector-close-p (vector *r* 0 0 *r*) (final-amplitudes '((hadamard 0) (cnot 0 1)) 2))))

(deftest ghz-state
    (:suite algorithms :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "Hadamard on qubit 0 and a chain of controlled NOTs gives (|0...0> + |1...1>)/sqrt 2")
  (with-factors ((n (integers 2 8)))
    (let ((amplitudes (final-amplitudes (cons '(hadamard 0)
                                              (loop for q from 1 below n collect `(cnot ,(1- q) ,q)))
                                        n))
          (expected (make-array (expt 2 n) :initial-element 0)))
      (setf (aref expected 0) *r*
            (aref expected (1- (expt 2 n))) *r*)
      (expect (vector-close-p expected amplitudes)))))

(defparameter *deutsch-jozsa*
  '((qnot 0) (hadamard 2) (hadamard 1) (hadamard 0)
    (oracle oracle-tt 2 1 0)
    (hadamard 2) (hadamard 1))
  "Deutsch and Jozsa's algorithm for two input qubits, 2 and 1, and the output qubit 0.")

(deftest deutsch-jozsa
    (:suite algorithms :claim "Deutsch-Jozsa reads 00 on its inputs with probability 1 for the 2 constant functions, and 0 for the 6 balanced ones")
  (dolist (table '((0 0 0 0) (1 1 1 1)))
    (expect (close-p 1 (first (outcome-probabilities (run-program *deutsch-jozsa* 3 table) '(2 1))))
            (said table)))
  (dolist (table '((0 0 1 1) (0 1 0 1) (0 1 1 0) (1 0 0 1) (1 0 1 0) (1 1 0 0)))
    (expect (close-p 0 (first (outcome-probabilities (run-program *deutsch-jozsa* 3 table) '(2 1))))
            (said table))))

(defparameter *grover*
  `((qnot 0) (hadamard 0) (hadamard 2) (hadamard 1)
    (oracle oracle-tt 2 1 0)
    (hadamard 2) (hadamard 1) (qnot 2) (qnot 1) (cphase 2 1 ,pi) (qnot 2) (qnot 1)
    (hadamard 2) (hadamard 1))
  "Grover's search of four items: one oracle call, with the output qubit 0 in
|->, then the inversion about the mean on the inputs 2 and 1.")

(deftest grover-finds-the-marked-item
    (:suite algorithms :claim "one Grover iteration finds the one marked item of four with probability 1, with one oracle call")
  (dotimes (marked 4)
    (let* ((table (loop for x below 4 collect (if (= x marked) 1 0)))
           (systems (run-program *grover* 3 table)))
      (expect (close-p 1 (nth marked (outcome-probabilities systems '(2 1)))) (said table))
      (expect (= 1 (qgame::expected-oracles systems))))))

(deftest spectors-examples-pass
    (:suite algorithms :claim "Spector's Grover programs, his own and the evolved ones, and the evolved AND-OR program score no misses")
  (let ((*standard-output* (make-broadcast-stream)))
    (destructuring-bind (misses max-error &rest more) (qgame::test-herbs-grover)
      (declare (ignore more))
      (expect (= 0 misses))
      (expect (< max-error 1d-12)))
    (destructuring-bind (misses max-error &rest more) (qgame::test-evolved-grover)
      (declare (ignore more))
      (expect (= 0 misses))
      ;; its angles are read as single floats
      (expect (< max-error 1d-6)))
    (destructuring-bind (misses max-error average-error max-oracles average-oracles)
        (qgame::test-evolved-and-or)
      (expect (= 0 misses))
      (expect (< max-error 0.48))
      ;; on CLISP these are single floats, so the average may round above the maximum
      (expect (<= average-error (+ max-error 1d-6)))
      (expect (<= average-oracles (+ max-oracles 1d-6)))
      (expect (<= max-oracles 1.000001)))))

(defun teleportation (theta)
  "A program that prepares qubit 0 with U-THETA of THETA and teleports it to qubit 2."
  `((u-theta 0 ,theta)
    (hadamard 1) (cnot 1 2)
    (cnot 0 1) (hadamard 0)
    (measure 1) (qnot 2) (end) (end)
    (measure 0) (u2 2 ,(/ pi 2) 0 0 ,(/ pi 2)) (end) (end)))

(deftest teleportation-moves-the-state
    (:suite algorithms :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "after teleportation, each of the four branches, of probability 1/4, holds qubit 0's first state on qubit 2")
  (with-factors ((theta *angle*))
    (let ((systems (run-program (teleportation theta) 3))
          (want0 (cos theta))
          (want1 (- (sin theta))))
      (expect (= 4 (length systems)))
      (dolist (system systems)
        (let* ((m (qgame::measurement-history system))
               (base (+ (if (= 1 (third (find 0 m :key #'first))) 1 0)
                        (if (= 1 (third (find 1 m :key #'first))) 2 0)))
               (a0 (aref (qgame::amplitudes system) base))
               (a1 (aref (qgame::amplitudes system) (+ base 4))))
          (expect (close-p 1/4 (qgame::prior-probability system) 1d-10))
          (expect (close-p (* 1/4 want0 want0) (expt (abs a0) 2) 1d-10))
          (expect (close-p (* 1/4 want1 want1) (expt (abs a1) 2) 1d-10))
          ;; the same state, not only the same probabilities: a0 : a1 = want0 : want1
          (expect (close-p 0 (abs (- (* a0 want1) (* a1 want0))) 1d-10))))
      (expect (vector-close-p (vector (* want0 want0) (* want1 want1))
                              (outcome-probabilities systems '(2)) 1d-10)))))
