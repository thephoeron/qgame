;;;; test/oracles.lisp -- oracle gates and their counts.

;;;; Copyright (c) 2026, the QGAME Authors.  MIT License; see LICENSE.

(in-package #:qgame/test)

(deftest oracle-flips-the-output-where-the-table-says-1
    (:suite oracles :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "on each basis state |x y>, ORACLE gives |x, y XOR f(x)>, the inputs named most significant first")
  (with-factors ((inputs (integers 1 3)))
    (let* ((table (draw (truth-table inputs)))
           (n (1+ inputs))
           (x (draw (integers 0 (1- (expt 2 inputs)))))
           (y (draw (integers 0 1)))
           ;; inputs are qubits N-1 .. 1, most significant first, and the output is qubit 0
           (qubits (append (loop for q from (1- n) downto 1 collect q) (list 0)))
           (qsys (fresh-system n (basis-state n (+ (* 2 x) y)))))
      (apply #'oracle qsys table qubits)
      (expect (vector-close-p (basis-state n (+ (* 2 x) (logxor y (nth x table))))
                              (qgame::amplitudes qsys) 0)
              (said (list table x y)))
      (expect (= 1 (qgame::oracle-count qsys))))))

(deftest oracle-matrix-is-a-permutation
    (:suite oracles :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "the matrix of an oracle has one 1 in each row and each column, and 0 elsewhere")
  (with-factors ((inputs (integers 0 4)))
    (let* ((matrix (qgame::binary-operator-matrix (draw (truth-table inputs))))
           (size (array-dimension matrix 0)))
      (expect-equal (expt 2 (1+ inputs)) size)
      (dotimes (i size)
        (expect (= 1 (loop for j below size sum (aref matrix i j))))
        (expect (= 1 (loop for j below size sum (aref matrix j i))))
        (dotimes (j size)
          (expect (member (aref matrix i j) '(0 1))))))))

(deftest oracle-tt-is-replaced
    (:suite oracles :claim "EXECUTE-QUANTUM-PROGRAM puts the oracle's truth table in place of ORACLE-TT")
  (let ((systems (run-program '((oracle oracle-tt 1 0)) 2 '(1 0))))
    (expect (vector-close-p (basis-state 2 1) (qgame::amplitudes (first systems)) 0))
    (expect-equal '((oracle (1 0) 1 0)) (qgame::instruction-history (first systems)))))

(deftest limited-oracle-stops-at-its-limit
    (:suite oracles :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "LIMITED-ORACLE acts and counts only while fewer than MAX-CALLS oracle calls have been made")
  (with-factors ((limit (integers 0 4)) (calls (integers 0 6)))
    (let* ((program (loop repeat calls collect `(limited-oracle ,limit oracle-tt 0)))
           (system (first (run-program program 1 '(1))))
           (made (min limit calls)))
      (expect (= made (qgame::oracle-count system)))
      ;; each call flips the qubit, as the table is (1)
      (expect (vector-close-p (basis-state 1 (mod made 2)) (qgame::amplitudes system) 0)))))

(deftest oracle-calls-add-up
    (:suite oracles :claim "ORACLE counts every call, and LIMITED-ORACLE counts the calls ORACLE made")
  (let ((system (first (run-program '((oracle oracle-tt 0) (oracle oracle-tt 0)
                                      (limited-oracle 3 oracle-tt 0) (limited-oracle 3 oracle-tt 0))
                                    1 '(0)))))
    (expect (= 3 (qgame::oracle-count system)))))

(deftest expected-oracles-weighs-by-probability
    (:suite oracles :claim "EXPECTED-ORACLES is the sum of each branch's oracle count times its probability")
  ;; Measure a qubit in an equal superposition; only the 1 branch calls the oracle twice.
  (let ((systems (run-program '((hadamard 0) (measure 0) (oracle oracle-tt 1) (oracle oracle-tt 1) (end) (end))
                              2 '(0))))
    (expect (close-p 1 (qgame::expected-oracles systems)))
    (expect-equal '(2 0) (mapcar #'qgame::oracle-count systems))))
