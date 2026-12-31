;;; The faults for deliberate-breaks.lisp: (DESCRIPTION FILE OLD NEW . TESTS).
(;; API
 ("a sixth symbol is exported" "packages.lisp" "#:test-quantum-program))" "#:test-quantum-program #:extra))"
  "EXPORTS-ARE-THE-PUBLISHED-API")
 ("the version is a number" "packages.lisp" "#.qgame-asd::*qgame-version*" "130"
  "EXPORTS-ARE-DEFINED" "VERSION-MATCHES-THE-SYSTEM")
 ("the version isn't SemVer" "qgame.asd" "(defparameter *qgame-version* \"1.4.0\")" "(defparameter *qgame-version* \"1.3\")"
  "VERSION-MATCHES-THE-SYSTEM")
 ("a dependency comes back" "qgame.asd" "    :serial t
    :components ((:file \"packages\")" "    :serial t
    :depends-on (:alexandria)
    :components ((:file \"packages\")"
  "DEPENDS-ON-NOTHING")
 ("HADAMARD has no docstring" "qgame.lisp" "  \"Quantum Hadamard gate\"
" ""
  "EVERYTHING-IS-DOCUMENTED")
 ("a slot has no documentation" "qgame.lisp" "
                     :documentation \"The number of qubits in the system.\")" ")"
  "SLOTS-ARE-DOCUMENTED")
 ;; Gates
 ("a new system starts in |1...1>" "qgame.lisp" "(setf (aref amps 0) 1.0L0)" "(setf (aref amps (1- (length amps))) 1.0L0)"
  "STARTS-IN-THE-ZERO-STATE" "BELL-STATE" "QUBIT-K-IS-BIT-K")
 ("HADAMARD has its minus sign in the first row" "qgame.lisp" "              (list (list (/ 1 (sqrt 2.0L0))  (/ 1 (sqrt 2.0L0)))
                    (list (/ 1 (sqrt 2.0L0))  (- (/ 1 (sqrt 2.0L0))))" "              (list (list (/ 1 (sqrt 2.0L0))  (- (/ 1 (sqrt 2.0L0))))
                    (list (/ 1 (sqrt 2.0L0))  (/ 1 (sqrt 2.0L0)))"
  "GATES-ON-BASIS-STATES" "GATES-AGREE-WITH-THEIR-DEFINITIONS" "SELF-INVERSE-GATES-UNDO-THEMSELVES" "DEUTSCH-JOZSA")
 ("CNOT takes its target as control" "qgame.lisp" "                      (0 0 1 0))
                  (list q1 q2)))" "                      (0 0 1 0))
                  (list q2 q1)))"
  "GATES-ON-BASIS-STATES" "BELL-STATE" "GHZ-STATE")
 ("the first qubit of a gate is the least significant" "qgame.lisp" "  (setq qubits (reverse qubits))
  (let ((number-of-iterations" "  (let ((number-of-iterations"
  "GATES-AGREE-WITH-THEIR-DEFINITIONS")
 ("U-THETA rotates the other way" "qgame.lisp" "               (list (list (cos theta)  (sin theta))
                     (list (- (sin theta))  (cos theta))" "               (list (list (cos theta)  (- (sin theta)))
                     (list (sin theta)  (cos theta))"
  "PARAMETRIZED-GATES-ON-BASIS-STATES" "GATES-AGREE-WITH-THEIR-DEFINITIONS" "TELEPORTATION-MOVES-THE-STATE")
 ("CPHASE turns the phase the other way" "qgame.lisp" "                     (list 0 0 1 0)
                     (list 0 0 0 (exp (* (sqrt -1.0L0) alpha)))" "                     (list 0 0 1 0)
                     (list 0 0 0 (exp (- (* (sqrt -1.0L0) alpha))))"
  "PARAMETRIZED-GATES-ON-BASIS-STATES")
 ("CPHASE-OLD has the same phase in both places" "qgame.lisp" "(list 0 0 (exp (- (* (sqrt -1.0L0) alpha))) 0)" "(list 0 0 (exp (* (sqrt -1.0L0) alpha)) 0)"
  "PARAMETRIZED-GATES-ON-BASIS-STATES")
 ("U2 has the wrong sign of PSI in a corner" "qgame.lisp" "(list (* (exp (* i (+ phi (- psi) alpha))) (sin theta))" "(list (* (exp (* i (+ phi psi alpha))) (sin theta))"
  "PARAMETRIZED-GATES-ON-BASIS-STATES" "GATES-AGREE-WITH-THEIR-DEFINITIONS")
 ("SWAP swaps nothing" "qgame.lisp" "                     (list 0 0 1 0)
                     (list 0 1 0 0)" "                     (list 0 1 0 0)
                     (list 0 0 1 0)"
  "GATES-ON-BASIS-STATES" "GATES-AGREE-WITH-THEIR-DEFINITIONS")
 ("NAND is the constant 1" "qgame.lisp" "(binary-operator-matrix '(1 1 1 0))" "(binary-operator-matrix '(1 1 1 1))"
  "GATES-ON-BASIS-STATES")
 ("QNOT does nothing" "qgame.lisp" "#2A((0 1)
                      (1 0))" "#2A((1 0)
                      (0 1))"
  "GATES-ON-BASIS-STATES" "QUBIT-K-IS-BIT-K")
 ("SRN is the identity" "qgame.lisp" "               (list (list (/ 1 (sqrt 2.0L0))  (- (/ 1 (sqrt 2.0L0))))
                     (list (/ 1 (sqrt 2.0L0))  (/ 1 (sqrt 2.0L0)))" "               (list (list 1 0)
                     (list 0 1)"
  "GATES-ON-BASIS-STATES" "GATES-AGREE-WITH-THEIR-DEFINITIONS")
 ("amplitudes grow by 1% each time one is set" "qgame.lisp" "(setf (aref (amplitudes qsys) numerical-address) new-value)" "(setf (aref (amplitudes qsys) numerical-address) (* 1.01 new-value))"
  "GATES-KEEP-THE-NORM")
 ("PRINTAMPS returns the amplitudes" "qgame.lisp" "  (print (amplitudes qsys))
  qsys)" "  (print (amplitudes qsys)))"
  "GATES-RETURN-THE-SYSTEM")
 ("PRINTAMPS prints nothing" "qgame.lisp" "  (print (amplitudes qsys))
  qsys)" "  (amplitudes qsys)
  qsys)"
  "PRINTAMPS-PRINTS-THE-AMPLITUDES")
 ;; Oracles
 ("the oracle flips where the table says 0" "qgame.lisp" "(if (zerop (nth i tt-right-column))" "(if (plusp (nth i tt-right-column))"
  "ORACLE-FLIPS-THE-OUTPUT-WHERE-THE-TABLE-SAYS-1" "ORACLE-TT-IS-REPLACED")
 ("a flip also keeps the diagonal" "qgame.lisp" "(setf (aref matrix offset (1+ offset)) 1" "(setf (aref matrix offset offset) 1 (aref matrix offset (1+ offset)) 1"
  "ORACLE-MATRIX-IS-A-PERMUTATION")
 ("ORACLE isn't counted" "qgame.lisp" "  (incf (oracle-count qsys))
  (apply-operator" "  (apply-operator"
  "ORACLE-FLIPS-THE-OUTPUT-WHERE-THE-TABLE-SAYS-1" "ORACLE-CALLS-ADD-UP" "EXPECTED-ORACLES-WEIGHS-BY-PROBABILITY" "GROVER-FINDS-THE-MARKED-ITEM")
 ("ORACLE-TT isn't replaced" "qgame.lisp" ":program (%substitute-oracle-tables
                        (subst oracle-tt 'ORACLE-TT pgm)
                        oracle-tt)" ":program pgm"
  "ORACLE-TT-IS-REPLACED" "DEUTSCH-JOZSA")
 ("LIMITED-ORACLE allows one call too many" "qgame.lisp" "(if (< (oracle-count qsys) max-calls)" "(if (<= (oracle-count qsys) max-calls)"
  "LIMITED-ORACLE-STOPS-AT-ITS-LIMIT" "ORACLE-CALLS-ADD-UP")
 ("expected oracles ignore probability" "qgame.lisp" "(* (prior-probability qsys)
                         (oracle-count qsys))" "(oracle-count qsys)"
  "EXPECTED-ORACLES-WEIGHS-BY-PROBABILITY")
 ;; Branching
 ("a 0-branch without an end is dropped" "qgame.lisp" "        ;; the else never ends
        (subseq program distance-to-first-unmatched-end)" "        ;; the else never ends
        nil"
  "BRANCHES-ARE-CUT-BY-THE-RULE")
 ("the 1-branch keeps its END" "qgame.lisp" "        (append (subseq program 0 (- distance-to-first-unmatched-end 1))
                (subseq program" "        (append (subseq program 0 distance-to-first-unmatched-end)
                (subseq program"
  "BRANCHES-ARE-CUT-BY-THE-RULE")
 ("ENDs close measurements in the wrong turn" "qgame.lisp" "(if (oddp num-ends)" "(if (evenp num-ends)"
  "UNMATCHED-END-DISTANCE" "BRANCHES-ARE-CUT-BY-THE-RULE")
 ("the 1 branch is recorded as 0" "qgame.lisp" "                                                                   'is 1)))" "                                                                   'is 0)))"
  "MEASUREMENT-SPLITS-IN-TWO" "TELEPORTATION-MOVES-THE-STATE")
 ("the 1 branch gets the probability of 0" "qgame.lisp" ":prior-probability (second probabilities)" ":prior-probability (first probabilities)"
  "BRANCH-PROBABILITY-IS-ITS-WEIGHT" "IMPOSSIBLE-BRANCH-STOPS")
 ("measuring 0 doesn't collapse" "qgame.lisp" "(0 (list (first pre-column) 0))" "(0 (list (first pre-column) (second pre-column)))"
  "MEASUREMENT-SPLITS-IN-TWO" "BRANCH-PROBABILITY-IS-ITS-WEIGHT" "TELEPORTATION-MOVES-THE-STATE")
 ("both systems run the 1-branch" "qgame.lisp" ":program (without-if-branch (rest (program qsys)))" ":program (without-else-branch (rest (program qsys)))"
  "BRANCHES-RUN-THEIR-OWN-CODE")
 ("impossible branches run on" "qgame.lisp" "          (zerop (prior-probability qsys)))" "          nil)"
  "IMPOSSIBLE-BRANCH-STOPS")
 ("HALT is run as a gate" "qgame.lisp" "      (if (%instruction-p instruction 'halt)" "      (if nil"
  "HALT-STOPS-A-SYSTEM" "SPECTORS-EXAMPLES-PASS")
 ("END flips qubit 0" "qgame.lisp" "  qsys)

(defun distance-to-next-unmatched-end" "  (qnot qsys 0))

(defun distance-to-next-unmatched-end"
  "STRAY-ENDS-DO-NOTHING")
 ("probabilities aren't squared" "qgame.lisp" "(expt (abs (get-addressed-amplitude qsys)) 2)" "(abs (get-addressed-amplitude qsys))"
  "MEASUREMENT-KEEPS-THE-BORN-PROBABILITIES" "DEUTSCH-JOZSA")
 ("branches' probabilities aren't added" "qgame.lisp" "(cons (+ (first l1) (first l2))" "(cons (first l1)"
  "MEASUREMENT-KEEPS-THE-BORN-PROBABILITIES" "TELEPORTATION-MOVES-THE-STATE")
 ("misses aren't counted" "qgame.lisp" "(if (> raw-error threshold) (incf misses))" "(if (> raw-error threshold) nil)"
  "TEST-QUANTUM-PROGRAM-SCORES" "TEST-QUANTUM-PROGRAM-REPORTS")
 ("the average error is the total" "qgame.lisp" "(setq average-error (/ total-error num-cases))" "(setq average-error total-error)"
  "TEST-QUANTUM-PROGRAM-SCORES")
 ("cases aren't printed at debug 2" "qgame.lisp" "(when (>= debug 2)" "(when (>= debug 3)"
  "TEST-QUANTUM-PROGRAM-REPORTS")
 ;; Compression
 ("the unitarity check doesn't conjugate" "gate-compression.lisp" "(conjugate (aref m j i))" "(aref m j i)"
  "CHECK-UNITARITY-MEASURES-THE-ERROR")
 ("the unitarity check finds no error" "gate-compression.lisp" "        (incf cumulative-error" "        (+ cumulative-error"
  "CHECK-UNITARITY-MEASURES-THE-ERROR" "NON-UNITARY-RESULTS-ARE-REFUSED")
 ("expanded gates take their targets in the wrong order" "gate-compression.lisp" "(let* ((targets (reverse targets))" "(let* ((targets targets)"
  "EXPANDED-GATES-AGREE-WITH-THEIR-DEFINITIONS" "COMPRESSED-PROGRAMS-RUN-THE-SAME" "EVERY-GATE-COMPRESSES")
 ("single gates are compressed" "gate-compression.lisp" "((<= (length seq) 1) ;; don't compress a single gate" "((< (length seq) 1) ;; don't compress a single gate"
  "COMPRESSION-KEEPS-WHAT-IT-CANNOT-COMPRESS")
 ("thorough compression compresses nothing" "gate-compression.lisp" "  (cond ((> (max-depth seq) *max-depth-for-compression*)" "  (cond ((>= (length seq) 0)"
  "THOROUGH-COMPRESSION-TAKES-SINGLE-GATES")
 ("compressed NAND is the constant 1" "gate-compression.lisp" "(nand (expand-matrix (binary-operator-matrix '(1 1 1 0))" "(nand (expand-matrix (binary-operator-matrix '(1 1 1 1))"
  "EVERY-GATE-COMPRESSES")
 ("compressed CPHASE-OLD has one phase" "gate-compression.lisp" "(list 0 0 (exp (- (* (sqrt -1) alpha))) 0)" "(list 0 0 (exp (* (sqrt -1) alpha)) 0)"
  "EVERY-GATE-COMPRESSES")
 ("PRINTAMPS and INSP are compressed" "gate-compression.lisp" "'halt 'printamps 'insp)" "'halt)"
  "PRINTING-AND-INSPECTING-ARE-NOT-COMPRESSED")
 ("depth doesn't limit compression" "gate-compression.lisp" "         seq)
        ((> (max-depth seq) *max-depth-for-compression*)" "         seq)
        ((> (max-depth seq) 1000)"
  "DEEP-SEQUENCES-ARE-LEFT-ALONE")
 ("histories keep the matrix" "gate-compression.lisp" "(list 'compressed (third gate-form))" "(list 'compressed (second gate-form))"
  "HISTORIES-HIDE-MATRICES")
 ("depth doesn't count the list itself" "gate-compression.lisp" "(1+ (apply #'max (mapcar #'max-depth tree)))" "(apply #'max 0 (mapcar #'max-depth tree))"
  "MAX-DEPTH-COUNTS-NESTING")
 ("MATRIX-GATE takes the qubits in the wrong order" "gate-compression.lisp" "(reverse (if (boundp '*all-qubits*)" "(identity (if (boundp '*all-qubits*)"
  "MATRIX-GATE-APPLIES-TO-THE-WHOLE-SYSTEM" "COMPRESSED-PROGRAMS-RUN-THE-SAME")
 ("a bound *ALL-QUBITS* is ignored" "gate-compression.lisp" "(if (boundp '*all-qubits*)" "(if nil"
  "BOUND-ALL-QUBITS-ARE-USED")
 ("unknown forms aren't named" "gate-compression.lisp" "(t (error \"QGAME can't compress the form ~S.\" gate-form))" "(t nil)"
  "UNKNOWN-FORMS-ARE-NOT-COMPRESSED")
 ;; Names from any package
 ("names aren't matched across packages" "qgame.lisp" "  (if (and (symbolp operator)
           (not (fboundp operator)))" "  (if nil"
  "PROGRAMS-RUN-FROM-ANY-PACKAGE" "BRANCHES-ARE-CUT-FROM-ANY-PACKAGE" "COMPRESSION-FROM-ANY-PACKAGE" "ORACLE-TABLES-FROM-ANY-PACKAGE")
 ("a symbol's own function is overridden" "qgame.lisp" "  (if (and (symbolp operator)
           (not (fboundp operator)))" "  (if (symbolp operator)"
  "OWN-FUNCTIONS-ARE-KEPT")
 ("ORACLE-TT is matched only in QGAME" "qgame.lisp" "(string= \"ORACLE-TT\" (symbol-name object))" "(eq object 'oracle-tt)"
  "ORACLE-TABLES-FROM-ANY-PACKAGE")
 ("LIMITED-ORACLE forms don't get the table" "qgame.lisp" "              (if (or (%instruction-p form 'oracle)
                      (%instruction-p form 'limited-oracle))" "              (if (%instruction-p form 'oracle)"
  "ORACLE-TABLES-FROM-ANY-PACKAGE")
 ("every form gets the table" "qgame.lisp" "              (if (or (%instruction-p form 'oracle)" "              (if (or t (%instruction-p form 'oracle)"
  "OWN-FUNCTIONS-ARE-KEPT")
 ;; Repeated qubits
 ("gates don't check for a repeated qubit" "qgame.lisp" "  (%check-distinct-qubits qubits)
  (map-qubit-combinations" "  (map-qubit-combinations"
  "REPEATED-QUBITS-ARE-REFUSED" "REPEATED-QUBITS-ARE-REFUSED-IN-PROGRAMS")
 ("ORACLE counts before it checks" "qgame.lisp" "  (%check-distinct-qubits qubits)
  (incf (oracle-count qsys))" "  (incf (oracle-count qsys))"
  "REPEATED-QUBITS-ARE-REFUSED")
 ("LIMITED-ORACLE doesn't check" "qgame.lisp" "  (%check-distinct-qubits qubits)
  (if (< (oracle-count qsys) max-calls)" "  (if (< (oracle-count qsys) max-calls)"
  "REPEATED-QUBITS-ARE-REFUSED")
 ("compression doesn't check for a repeated qubit" "gate-compression.lisp" "  (%check-distinct-qubits targets)
" ""
  "REPEATED-QUBITS-ARE-REFUSED-IN-PROGRAMS")
 ("the message doesn't say what is wrong" "qgame.lisp" "is named more than once in the qubits" "is wrong in the qubits"
  "REPEATED-QUBITS-ARE-REFUSED")
 ("function objects are taken for names" "qgame.lisp" "  (if (and (symbolp operator)
           (not (fboundp operator)))" "  (if (and t
           (not (fboundp operator)))"
  "FUNCTION-OBJECTS-ARE-GATES")
 ("an atom is read as a form" "qgame.lisp" "  (and (consp form)
       (eq name" "  (and t
       (eq name"
  "ATOMS-ARE-NO-INSTRUCTIONS"))
