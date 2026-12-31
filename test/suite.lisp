;;;; test/suite.lisp -- the suites, and the helpers that the tests share.

;;;; Copyright (c) 2026, the QGAME Authors.  MIT License; see LICENSE.

(in-package #:qgame/test)

;;; Run the tests with (asdf:test-system "qgame"), or
;;; (cl-falsify:run 'qgame/test:all).
;;;
;;; Each test states a claim that a run could show to be false.  Tests of one
;;; fixed case run once.  Tests over drawn inputs run 150 trials and ask for a
;;; failure rate below 1/50 at 95% confidence ((trials-needed 1/50) is 149).
;;; cl-falsify prints the seed of each run and of each failing trial, and
;;; replays a failure from its seed before it gives a verdict.  A pass
;;; corroborates a claim; it never proves it.
;;;
;;; The expected matrices and states come from the published definitions,
;;; written out again here rather than taken from QGAME: Nielsen and Chuang,
;;; Quantum Computation and Quantum Information (2000), for the Hadamard, NOT,
;;; controlled NOT, swap and controlled phase gates, and Lee Spector's QGAME
;;; documentation (docs/index.md and the docstrings) for the gates that are
;;; his own: SRN, U-THETA, U2 and CPHASE-OLD.
;;;
;;; No string in these files spans two lines, so the tests read the same
;;; whether a checkout has LF or CR LF line endings.

(defsuite all
  :documentation "Every test of QGAME.")
(defsuite api :parent all
  :documentation "The package, the system and the documentation.")
(defsuite gates :parent all
  :documentation "The gates, their matrices, and the order of qubits.")
(defsuite oracles :parent all
  :documentation "Oracle gates and their counts.")
(defsuite branching :parent all
  :documentation "Measurement, branching, HALT and the probabilities of outcomes.")
(defsuite names :parent all
  :documentation "Programs written with the symbols of any package.")
(defsuite algorithms :parent all
  :documentation "Whole quantum algorithms whose results are known.")
(defsuite compression :parent all
  :documentation "MATRIX-GATE, gate compression and the unitarity check.")

;;; Numbers

(defparameter *tolerance* 1d-12
  "How far apart two amplitudes or probabilities may be and still count as equal.")

(defun close-p (a b &optional (tolerance *tolerance*))
  "True when the numbers A and B differ by at most TOLERANCE."
  (<= (abs (- a b)) tolerance))

(defun vector-close-p (a b &optional (tolerance *tolerance*))
  "True when the sequences A and B have the same length and their elements
are pairwise within TOLERANCE."
  (and (= (length a) (length b))
       (every (lambda (x y) (close-p x y tolerance)) a b)))

(defun norm-squared (amplitudes)
  "The sum of the squared magnitudes of AMPLITUDES."
  (reduce #'+ (map 'list (lambda (a) (expt (abs a) 2)) amplitudes)))

(defparameter *r* (/ 1 (sqrt 2d0))
  "One over the square root of two, as a double float.")

(defparameter *i* #c(0d0 1d0)
  "The imaginary unit, as a complex double float.")

;;; Quantum systems

(defun fresh-system (number-of-qubits &optional amplitudes)
  "A new quantum system of NUMBER-OF-QUBITS qubits, with AMPLITUDES, a vector
that becomes its own, or else in the state of all zeros."
  (if amplitudes
      (make-instance 'quantum-system :number-of-qubits number-of-qubits
                                     :amplitudes amplitudes)
      (make-instance 'quantum-system :number-of-qubits number-of-qubits)))

(defun basis-state (number-of-qubits index)
  "The amplitudes of the basis state INDEX of NUMBER-OF-QUBITS qubits."
  (let ((amplitudes (make-array (expt 2 number-of-qubits) :initial-element 0d0)))
    (setf (aref amplitudes index) 1d0)
    amplitudes))

(defun apply-form (qsys form)
  "Apply the gate FORM, as it is written in a quantum program, to QSYS."
  (apply (first form) qsys (rest form)))

(defun run-program (program number-of-qubits &optional oracle)
  "The quantum systems that PROGRAM leaves, with ORACLE as its oracle's truth table."
  (execute-quantum-program program number-of-qubits oracle))

(defun final-amplitudes (program number-of-qubits &optional oracle)
  "The amplitudes that PROGRAM, which mustn't measure, leaves."
  (let ((systems (run-program program number-of-qubits oracle)))
    (assert (= 1 (length systems)))
    (qgame::amplitudes (first systems))))

(defun outcome-probabilities (systems qubits)
  "The probabilities of the outcomes of QUBITS across SYSTEMS, the most
significant qubit first."
  (qgame::multi-qsys-output-probabilities systems qubits))

;;; The definition of applying a gate, written independently of QGAME: the
;;; first qubit named is the most significant bit of the gate's row index, and
;;; qubit K is bit K of an amplitude's index.

(defun gate-row (index qubits)
  "The row of a gate on QUBITS that the basis state INDEX selects."
  (let ((row 0))
    (dolist (qubit qubits row)
      (setf row (+ (* 2 row) (if (logbitp qubit index) 1 0))))))

(defun reference-apply (matrix qubits amplitudes)
  "The amplitudes that result from applying MATRIX to QUBITS of AMPLITUDES."
  (let* ((size (length amplitudes))
         (result (make-array size :initial-element 0d0))
         (mask (reduce #'logior (mapcar (lambda (qubit) (ash 1 qubit)) qubits))))
    (dotimes (i size result)
      (dotimes (j size)
        (when (= (logandc2 i mask) (logandc2 j mask))
          (incf (aref result i)
                (* (aref matrix (gate-row i qubits) (gate-row j qubits))
                   (aref amplitudes j))))))))

(defun reference-matrix (form)
  "The matrix of the gate FORM, from its published definition."
  (destructuring-bind (name &rest arguments) form
    (flet ((m (&rest rows)
             (make-array (list (length rows) (length rows)) :initial-contents rows)))
      (ecase name
        (qnot (m '(0 1) '(1 0)))
        (cnot (m '(1 0 0 0) '(0 1 0 0) '(0 0 0 1) '(0 0 1 0)))
        (swap (m '(1 0 0 0) '(0 0 1 0) '(0 1 0 0) '(0 0 0 1)))
        (hadamard (m (list *r* *r*) (list *r* (- *r*))))
        (srn (m (list *r* (- *r*)) (list *r* *r*)))
        (nand (m '(0 1 0 0 0 0 0 0) '(1 0 0 0 0 0 0 0)
                 '(0 0 0 1 0 0 0 0) '(0 0 1 0 0 0 0 0)
                 '(0 0 0 0 0 1 0 0) '(0 0 0 0 1 0 0 0)
                 '(0 0 0 0 0 0 1 0) '(0 0 0 0 0 0 0 1)))
        (u-theta (let ((theta (second arguments)))
                   (m (list (cos theta) (sin theta)) (list (- (sin theta)) (cos theta)))))
        (cphase (m '(1 0 0 0) '(0 1 0 0) '(0 0 1 0)
                   (list 0 0 0 (exp (* *i* (third arguments))))))
        (cphase-old (let ((alpha (third arguments)))
                      (m '(1 0 0 0) '(0 1 0 0)
                         (list 0 0 0 (exp (* *i* alpha)))
                         (list 0 0 (exp (- (* *i* alpha))) 0))))
        (u2 (destructuring-bind (phi theta psi alpha) (rest arguments)
              ;; U(phi) R(theta) U(psi) e^(i alpha), multiplied out by hand.
              (let ((u-phi (m (list (exp (- (* *i* phi))) 0) (list 0 (exp (* *i* phi)))))
                    (r (m (list (cos theta) (- (sin theta))) (list (sin theta) (cos theta))))
                    (u-psi (m (list (exp (- (* *i* psi))) 0) (list 0 (exp (* *i* psi))))))
                (scale (exp (* *i* alpha)) (product u-phi (product r u-psi))))))))))

(defun form-qubits (form)
  "The qubits that the gate FORM acts on, in the order the gate takes them."
  (destructuring-bind (name &rest arguments) form
    (case name
      ((u-theta u2) (list (first arguments)))
      ((cphase cphase-old) (list (first arguments) (second arguments)))
      (t arguments))))

(defun product (a b)
  "The product of the square matrices A and B."
  (let* ((n (array-dimension a 0))
         (c (make-array (list n n) :initial-element 0)))
    (dotimes (i n c)
      (dotimes (j n)
        (dotimes (k n)
          (incf (aref c i j) (* (aref a i k) (aref b k j))))))))

(defun scale (factor matrix)
  "MATRIX with each element multiplied by FACTOR."
  (let* ((n (array-dimension matrix 0))
         (c (make-array (list n n))))
    (dotimes (i n c)
      (dotimes (j n)
        (setf (aref c i j) (* factor (aref matrix i j)))))))

;;; Generators

(defparameter *angle* (floats (- (* 2 pi)) (* 2 pi))
  "Angles in radians, from minus to plus two pi.")

(defun distinct-qubits (prng count number-of-qubits)
  "COUNT different qubits of NUMBER-OF-QUBITS, in a random order, drawn with PRNG."
  (let ((pool (loop for q below number-of-qubits collect q))
        (chosen '()))
    (dotimes (k count (nreverse chosen))
      (let ((q (nth (prng-below prng (length pool)) pool)))
        (push q chosen)
        (setf pool (remove q pool))))))

(defun draw-gate (prng number-of-qubits)
  "A gate form that fits in NUMBER-OF-QUBITS qubits, drawn with PRNG."
  (let* ((names (append '(qnot hadamard srn u-theta u2)
                        (when (>= number-of-qubits 2) '(cnot swap cphase cphase-old))
                        (when (>= number-of-qubits 3) '(nand))))
         (name (nth (prng-below prng (length names)) names))
         (angle (lambda () (draw *angle* prng))))
    (case name
      ((qnot hadamard srn) (list* name (distinct-qubits prng 1 number-of-qubits)))
      ((cnot swap) (list* name (distinct-qubits prng 2 number-of-qubits)))
      (nand (list* name (distinct-qubits prng 3 number-of-qubits)))
      (u-theta (list name (first (distinct-qubits prng 1 number-of-qubits)) (funcall angle)))
      ((cphase cphase-old) (append (list name) (distinct-qubits prng 2 number-of-qubits)
                                   (list (funcall angle))))
      (u2 (list name (first (distinct-qubits prng 1 number-of-qubits))
                (funcall angle) (funcall angle) (funcall angle) (funcall angle))))))

(defun circuit (&key (min-qubits 1) (max-qubits 4) (max-gates 8))
  "A generator of (NUMBER-OF-QUBITS GATES): a number of qubits and a list of
gate forms that fit in them, with no measurements."
  (make-generator
   (lambda (prng)
     (let ((n (+ min-qubits (prng-below prng (1+ (- max-qubits min-qubits))))))
       (list n (loop repeat (prng-below prng (1+ max-gates)) collect (draw-gate prng n)))))
   "a circuit"))

(defun state-of (number-of-qubits)
  "A generator of normalized complex amplitudes of NUMBER-OF-QUBITS qubits."
  (make-generator
   (lambda (prng)
     (let* ((size (expt 2 number-of-qubits))
            (amplitudes (make-array size)))
       (dotimes (k size)
         (setf (aref amplitudes k) (complex (- (* 2 (prng-float prng)) 1)
                                            (- (* 2 (prng-float prng)) 1))))
       (let ((norm (sqrt (norm-squared amplitudes))))
         (map-into amplitudes (lambda (a) (/ a norm)) amplitudes))))
   "a normalized state"))

(defun truth-table (inputs)
  "A generator of oracle truth tables for INPUTS input qubits."
  (make-generator
   (lambda (prng)
     (loop repeat (expt 2 inputs) collect (prng-below prng 2)))
   "a truth table"))

(defun said (object)
  "OBJECT printed readably, to describe a prediction."
  (let ((*package* (find-package '#:qgame/test)))
    (prin1-to-string object)))
