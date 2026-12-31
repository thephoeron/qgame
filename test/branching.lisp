;;;; test/branching.lisp -- measurement, branching, HALT and outcome probabilities.

;;;; Copyright (c) 2026, the QGAME Authors.  MIT License; see LICENSE.

(in-package #:qgame/test)

;;; The rule, from QGAME's documentation: (MEASURE q) <1-branch> (END)
;;; <0-branch> (END).  Without the second END, the 1 case ends after its
;;; branch; without the first, there is no 0-branch; unmatched ENDs are ignored.
;;; The programs below are the ones in Lee Spector's own test code for
;;; WITHOUT-IF-BRANCH and WITHOUT-ELSE-BRANCH, as they stand after a MEASURE has
;;; been taken off; the expected results are worked out by hand from the rule.

(defparameter *p1* '((foo) (bar) (end) (baz) (bingo) (end) (biff) (boff))
  "Spector's first test program: two flat branches and a tail.")

(defparameter *p2* '((foo) (bar) (measure 0) (blink) (end) (blank) (end) (end)
                     (baz) (bingo) (measure 1) (plonk) (end) (plank) (end) (end)
                     (biff) (boff))
  "Spector's second test program: a measurement nested in each branch.")

(defparameter *p4* '((end) (measure 1) (end) (end) (measure 1) (end))
  "Spector's fourth test program: an empty 1-branch and a 0-branch with no end.")

(deftest branches-are-cut-by-the-rule
    (:suite branching :claim "WITHOUT-IF-BRANCH and WITHOUT-ELSE-BRANCH keep the branch the rule says, and the code after both")
  (expect-equal '((foo) (bar) (biff) (boff)) (qgame::without-else-branch *p1*))
  (expect-equal '((baz) (bingo) (biff) (boff)) (qgame::without-if-branch *p1*))
  (expect-equal '((foo) (bar) (measure 0) (blink) (end) (blank) (end) (biff) (boff))
                (qgame::without-else-branch *p2*))
  (expect-equal '((baz) (bingo) (measure 1) (plonk) (end) (plank) (end) (biff) (boff))
                (qgame::without-if-branch *p2*))
  (expect-equal '() (qgame::without-else-branch *p4*))
  (expect-equal '((measure 1) (end) (end) (measure 1) (end)) (qgame::without-if-branch *p4*))
  ;; No END at all: everything is the 1-branch.
  (expect-equal '((foo) (bar)) (qgame::without-else-branch '((foo) (bar))))
  (expect-equal '() (qgame::without-if-branch '((foo) (bar))))
  ;; One END: the 0-branch runs to the end of the program.
  (expect-equal '((foo)) (qgame::without-else-branch '((foo) (end) (bar))))
  (expect-equal '((bar)) (qgame::without-if-branch '((foo) (end) (bar)))))

(deftest unmatched-end-distance
    (:suite branching :claim "DISTANCE-TO-NEXT-UNMATCHED-END counts to the first END that closes no MEASURE, or gives 0")
  (expect (= 3 (qgame::distance-to-next-unmatched-end *p1*)))
  (expect (= 8 (qgame::distance-to-next-unmatched-end *p2*)))
  (expect (= 1 (qgame::distance-to-next-unmatched-end *p4*)))
  (expect (= 0 (qgame::distance-to-next-unmatched-end '((foo) (measure 0) (end) (end)))))
  (expect (= 0 (qgame::distance-to-next-unmatched-end '()))))

(deftest measurement-splits-in-two
    (:suite branching :claim "measuring a qubit in equal superposition gives a 1 system and a 0 system, each of probability 1/2, collapsed and not renormalized")
  (let ((systems (run-program '((hadamard 0) (measure 0) (end) (end)) 1)))
    (expect (= 2 (length systems)))
    (destructuring-bind (one zero) systems
      (expect (close-p 1/2 (qgame::prior-probability one)))
      (expect (close-p 1/2 (qgame::prior-probability zero)))
      (expect-equal '((0 qgame::is 1)) (qgame::measurement-history one))
      (expect-equal '((0 qgame::is 0)) (qgame::measurement-history zero))
      (expect (vector-close-p (vector 0 *r*) (qgame::amplitudes one)))
      (expect (vector-close-p (vector *r* 0) (qgame::amplitudes zero))))))

(deftest branches-run-their-own-code
    (:suite branching :claim "the 1 system runs only the 1-branch and the 0 system only the 0-branch, and both run the code after the second END")
  (let ((systems (run-program '((hadamard 0) (measure 0) (qnot 1) (end) (qnot 2) (end) (qnot 3)) 4)))
    (destructuring-bind (one zero) systems
      ;; 1 system: qubits 0, 1 and 3 are 1; 0 system: qubits 2 and 3.
      (expect (close-p *r* (aref (qgame::amplitudes one) #b1011)))
      (expect (close-p *r* (aref (qgame::amplitudes zero) #b1100)))
      (expect-equal '((hadamard 0) (measure 0) (qnot 1) (qnot 3)) (qgame::instruction-history one))
      (expect-equal '((hadamard 0) (measure 0) (qnot 2) (qnot 3)) (qgame::instruction-history zero)))))

(deftest impossible-branch-stops
    (:suite branching :claim "a branch of probability 0 runs none of its code")
  (let ((systems (run-program '((measure 0) (qnot 1) (end) (qnot 2) (end) (qnot 3)) 4)))
    (destructuring-bind (one zero) systems
      (expect (zerop (qgame::prior-probability one)))
      (expect-equal '((measure 0)) (qgame::instruction-history one))
      (expect (= 1 (qgame::prior-probability zero)))
      (expect (close-p 1 (aref (qgame::amplitudes zero) #b1100))))))

(deftest halt-stops-a-system
    (:suite branching :claim "HALT ends a system's run, and the instructions after it aren't run")
  (let ((systems (run-program '((qnot 0) (halt) (qnot 0)) 1)))
    (expect (= 1 (length systems)))
    (expect (vector-close-p (basis-state 1 1) (qgame::amplitudes (first systems)) 0))
    (expect-equal '((qnot 0) (halt)) (qgame::instruction-history (first systems)))))

(deftest stray-ends-do-nothing
    (:suite branching :claim "an END outside a measurement changes nothing")
  (expect (vector-close-p (basis-state 1 1) (final-amplitudes '((qnot 0) (end)) 1) 0))
  (expect (vector-close-p (basis-state 1 0) (final-amplitudes '((end)) 1) 0)))

(defun measured-circuit ()
  "A generator of (NUMBER-OF-QUBITS GATES MEASURED PROGRAM): a circuit, the
qubits it then measures, and the program that runs the circuit and measures
them one after another, with gates of the circuit again in some branches."
  (make-generator
   (lambda (prng)
     (destructuring-bind (n gates) (draw (circuit :max-qubits 3 :max-gates 6) prng)
       (let ((measured (distinct-qubits prng (1+ (prng-below prng n)) n)))
         (list n gates measured
               (append gates
                       (loop for q in measured
                             append (list (list 'measure q) (list 'end) (list 'end))))))))
   "a measured circuit"))

(deftest measurement-keeps-the-born-probabilities
    (:suite branching :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "measuring qubits leaves their outcome probabilities, summed over the branches, as the Born rule gives them before measurement")
  (with-factors ((m (measured-circuit)))
    (destructuring-bind (n gates measured program) m
      (let ((before (qgame::qc-output-probabilities (first (run-program gates n)) measured))
            (after (outcome-probabilities (run-program program n) measured)))
        (expect (vector-close-p before after 1d-10))
        (expect (close-p 1 (reduce #'+ after) 1d-10))))))

(deftest branch-probability-is-its-weight
    (:suite branching :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "each final system's prior probability equals the sum of its squared amplitudes, and the priors sum to 1")
  (with-factors ((m (measured-circuit)))
    (destructuring-bind (n gates measured program) m
      (declare (ignore gates measured))
      (let ((systems (run-program program n)))
        (dolist (system systems)
          (expect (close-p (qgame::prior-probability system)
                           (norm-squared (qgame::amplitudes system)) 1d-10)))
        (expect (close-p 1 (reduce #'+ (mapcar #'qgame::prior-probability systems)) 1d-10))))))

(deftest test-quantum-program-scores
    (:suite branching :claim "TEST-QUANTUM-PROGRAM gives misses, maximum and average error, and maximum and average expected oracles")
  ;; Copy the input to the output: right for the cases (0) -> 0 and (1) -> 1,
  ;; and wrong for the case that asks for 1 when the oracle is (0).
  (destructuring-bind (misses max-error average-error max-oracles average-oracles)
      (test-quantum-program '((oracle oracle-tt 0))
                            :num-qubits 1
                            :cases '(((0) 0) ((1) 1) ((0) 1))
                            :final-measurement-qubits '(0)
                            :threshold 0.48)
    (expect (= 1 misses))
    (expect (close-p 1 max-error))
    (expect (close-p 1/3 average-error))
    (expect (= 1 max-oracles))
    (expect (= 1 average-oracles))))

(deftest test-quantum-program-reports
    (:suite branching :claim "with DEBUG 1 and 2, TEST-QUANTUM-PROGRAM prints its totals, and each case too at 2")
  (flet ((output (debug)
           (with-output-to-string (*standard-output*)
             (test-quantum-program '((hadamard 0))
                                   :num-qubits 1 :cases '(((0) 0)) :final-measurement-qubits '(0)
                                   :threshold 0.48 :debug debug))))
    (let ((none (output 0)) (some (output 1)) (more (output 2)))
      (expect (string= "" none))
      (expect (search "Misses:1" some))
      (expect (search "Average expected oracles:0" some))
      (expect (not (search "Case:" some)))
      (expect (search "Case:" more)))))
