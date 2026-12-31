# Gate Reference

A QGAME program can use 18 instructions: the gates, the oracles, the forms
of measurement and branching, two forms for looking inside a running system,
and the compressed gate. This page has an entry for each, with its syntax,
what it does, its matrix where it has a fixed form, and an example.

Each matrix below is the one in QGAME's code. Its rows and columns are in
binary order of the gate's qubits as the form names them, the first one the
most significant bit: in `(cnot c t)`, row and column 2 are the state with
`c` = 1 and `t` = 0. The matrices of QNOT, CNOT, SWAP, HADAMARD and CPHASE
are the standard ones for those gates, and those of Lee Spector's own gates,
SRN, U-THETA, CPHASE-OLD and U2, agree with his [notes](spector-notes.md) and
docstrings. The test
`gates-agree-with-their-definitions` checks every gate against its matrix, on
random states and random qubits.

The examples print each matrix as QGAME applies it, rounded to four places,
with the helpers below. `show-matrix` runs the gate on each basis state in
turn: column _j_ of the matrix is the state the gate makes of the basis state
_j_. It names the gate's qubits from the highest down to 0, so that the
system's own order of bits is the gate's.

| Section | Entries |
|---|---|
| [Helpers](#helpers) | `tidy`, `basis-program`, `show-matrix` |
| [Gates on One Qubit](#gates-on-one-qubit) | `qnot`, `srn`, `hadamard`, `u-theta`, `u2` |
| [Gates on Two Qubits](#gates-on-two-qubits) | `cnot`, `swap`, `cphase`, `cphase-old` |
| [Gates on Three Qubits](#gates-on-three-qubits) | `nand` |
| [Oracles](#oracles) | `oracle`, `limited-oracle` |
| [Measurement and Branching](#measurement-and-branching) | `measure`, `end`, `halt` |
| [Looking Inside](#looking-inside) | `printamps`, `insp` |
| [Compressed Gates](#compressed-gates) | `matrix-gate` |

---

## Helpers

```lisp
(defun tidy (number)
  "NUMBER rounded to four decimal places: an integer when it rounds to one,
and a real number when its imaginary part rounds to zero."
  (flet ((round-4 (x)
           (let ((rounded (/ (round x 1/10000) 10000)))
             (if (integerp rounded) rounded (float rounded 1.0)))))
    (let ((real (round-4 (realpart number)))
          (imaginary (round-4 (imagpart number))))
      (if (zerop imaginary) real (complex real imaginary)))))

(defun basis-program (index number-of-qubits)
  "A program that turns |0...0> into the basis state INDEX of NUMBER-OF-QUBITS
qubits: a NOT on each qubit whose bit of INDEX is 1."
  (loop for qubit below number-of-qubits
        when (logbitp qubit index)
          collect (list 'qnot qubit)))

(defun show-matrix (form number-of-qubits &optional oracle-table)
  "Print the matrix, rounded, that the gate FORM applies to a system of
NUMBER-OF-QUBITS qubits, one row to a line: column J is the state that FORM
makes of the basis state J."
  (let* ((size (expt 2 number-of-qubits))
         (columns (loop for j below size
                        collect (qgame::amplitudes
                                 (first (execute-quantum-program
                                         (append (basis-program j number-of-qubits)
                                                 (list form))
                                         number-of-qubits
                                         oracle-table))))))
    (dotimes (i size (values))
      (format t "~{~A~^ ~}~%" (loop for column in columns
                                    collect (tidy (aref column i)))))))

(show-matrix '(qnot 0) 1)
;; prints: 0 1
;; prints: 1 0
```

---

## Gates on One Qubit

### `qnot`

**Syntax:** `(qnot q)`

The NOT gate, also called X: it exchanges the amplitudes of qubit `q` being
0 and 1.

```text
| 0  1 |
| 1  0 |
```

```lisp
(show-matrix '(qnot 0) 1)
;; prints: 0 1
;; prints: 1 0
```

### `srn`

**Syntax:** `(srn q)`

Spector's square root of NOT. Applied twice, it turns &#124;0&#x27E9; into
&#124;1&#x27E9;, and &#124;1&#x27E9; into &minus;&#124;0&#x27E9;: NOT, with the sign of one
amplitude changed.

```text
| 1/√2  -1/√2 |
| 1/√2   1/√2 |
```

```lisp
(show-matrix '(srn 0) 1)
;; prints: 0.7071 -0.7071
;; prints: 0.7071  0.7071

(map 'list #'tidy (qgame::amplitudes (first (execute-quantum-program '((srn 0) (srn 0)) 1))))
;; => (0 1)

(map 'list #'tidy (qgame::amplitudes (first (execute-quantum-program '((qnot 0) (srn 0) (srn 0)) 1))))
;; => (-1 0)
```

### `hadamard`

**Syntax:** `(hadamard q)`

The Hadamard gate: it turns &#124;0&#x27E9; into an equal superposition of
&#124;0&#x27E9; and &#124;1&#x27E9;, and &#124;1&#x27E9; into the same with the sign of
&#124;1&#x27E9; changed.

```text
| 1/√2   1/√2 |
| 1/√2  -1/√2 |
```

```lisp
(show-matrix '(hadamard 0) 1)
;; prints: 0.7071  0.7071
;; prints: 0.7071 -0.7071
```

### `u-theta`

**Syntax:** `(u-theta q theta)`

A rotation by the angle `theta`, in radians, a real number. Give it as a
long float (see [Precision](usage.md#precision)).

```text
|  cos θ   sin θ |
| -sin θ   cos θ |
```

With `theta` = &pi;/6:

```lisp
(show-matrix `(u-theta 0 ,(/ pi 6)) 1)
;; prints:  0.866 0.5
;; prints: -0.5   0.866
```

### `u2`

**Syntax:** `(u2 q phi theta psi alpha)`

The general gate on one qubit, with four real angles: a phase rotation by
`psi`, a rotation by `theta`, a phase rotation by `phi`, and a global phase
`alpha`. Spector's code multiplies them out:

```text
| e^(i(-φ-ψ+α)) cos θ   -e^(i(-φ+ψ+α)) sin θ |
| e^(i(φ-ψ+α)) sin θ     e^(i(φ+ψ+α)) cos θ  |
```

With only `theta`, it is a rotation the other way from U-THETA; with only
`phi` and `psi`, it changes phases alone:

```lisp
(show-matrix `(u2 0 0d0 ,(/ pi 4) 0d0 0d0) 1)
;; prints: 0.7071 -0.7071
;; prints: 0.7071  0.7071

(show-matrix `(u2 0 ,(/ pi 4) 0d0 ,(/ pi 4) 0d0) 1)
;; prints: #C(0 -1) 0
;; prints: 0        #C(0 1)
```

---

## Gates on Two Qubits

### `cnot`

**Syntax:** `(cnot control target)`

The controlled NOT: a NOT on `target` when `control` is 1.

```text
| 1  0  0  0 |
| 0  1  0  0 |
| 0  0  0  1 |
| 0  0  1  0 |
```

```lisp
(show-matrix '(cnot 1 0) 2)
;; prints: 1 0 0 0
;; prints: 0 1 0 0
;; prints: 0 0 0 1
;; prints: 0 0 1 0
```

### `swap`

**Syntax:** `(swap q1 q2)`

Exchanges the values of two qubits.

```text
| 1  0  0  0 |
| 0  0  1  0 |
| 0  1  0  0 |
| 0  0  0  1 |
```

```lisp
(show-matrix '(swap 1 0) 2)
;; prints: 1 0 0 0
;; prints: 0 0 1 0
;; prints: 0 1 0 0
;; prints: 0 0 0 1
```

### `cphase`

**Syntax:** `(cphase control target alpha)`

The controlled phase gate: it multiplies the amplitude of both qubits being
1 by e<sup>iα</sup>, for a real angle `alpha`. Since it changes only that
amplitude, which qubit is the control makes no difference.

```text
| 1  0  0  0      |
| 0  1  0  0      |
| 0  0  1  0      |
| 0  0  0  e^(iα) |
```

With `alpha` = &pi;/2, e<sup>iα</sup> is _i_:

```lisp
(show-matrix `(cphase 1 0 ,(/ pi 2)) 2)
;; prints: 1 0 0 0
;; prints: 0 1 0 0
;; prints: 0 0 1 0
;; prints: 0 0 0 #C(0 1)
```

### `cphase-old`

**Syntax:** `(cphase-old control target alpha)`

Spector's earlier controlled phase gate, which his notes keep beside
CPHASE. When `control` is 1, it applies a NOT to `target` and changes the
phases: unlike CPHASE, it changes which states are measured.

```text
| 1  0  0        0      |
| 0  1  0        0      |
| 0  0  0        e^(iα) |
| 0  0  e^(-iα)  0      |
```

```lisp
(show-matrix `(cphase-old 1 0 ,(/ pi 2)) 2)
;; prints: 1 0 0        0
;; prints: 0 1 0        0
;; prints: 0 0 0        #C(0 1)
;; prints: 0 0 #C(0 -1) 0
```

---

## Gates on Three Qubits

### `nand`

**Syntax:** `(nand in1 in2 out)`

A reversible NAND: a NOT on `out` unless `in1` and `in2` are both 1. On a
basis state, it leaves the inputs alone and adds their NAND to `out`,
modulo 2. Its matrix is the oracle's for the truth table `(1 1 1 0)`: pairs
of rows exchanged, except the last pair.

```lisp
(show-matrix '(nand 2 1 0) 3)
;; prints: 0 1 0 0 0 0 0 0
;; prints: 1 0 0 0 0 0 0 0
;; prints: 0 0 0 1 0 0 0 0
;; prints: 0 0 1 0 0 0 0 0
;; prints: 0 0 0 0 0 1 0 0
;; prints: 0 0 0 0 1 0 0 0
;; prints: 0 0 0 0 0 0 1 0
;; prints: 0 0 0 0 0 0 0 1
```

---

## Oracles

### `oracle`

**Syntax:** `(oracle oracle-tt q1 ... qn out)`

A call to the oracle, the black-box function from _n_ bits to one bit whose
property the program has to find. `oracle-tt` has to appear as it is: QGAME
replaces it with the case's truth table before the program runs. On a basis
state, the oracle adds the function of the input qubits `q1` to `qn`, the
most significant first, to `out`, modulo 2. Its matrix exchanges each pair
of rows whose input makes the function 1. Each call adds one to the system's
count of oracle calls. The [usage guide](usage.md#oracles) has more.

The function that returns its one input, with the table `(0 1)`, makes the
oracle a CNOT; the one that negates it, `(1 0)`, flips the output when the
input is 0:

```lisp
(show-matrix '(oracle oracle-tt 1 0) 2 '(0 1))
;; prints: 1 0 0 0
;; prints: 0 1 0 0
;; prints: 0 0 0 1
;; prints: 0 0 1 0

(show-matrix '(oracle oracle-tt 1 0) 2 '(1 0))
;; prints: 0 1 0 0
;; prints: 1 0 0 0
;; prints: 0 0 1 0
;; prints: 0 0 0 1
```

### `limited-oracle`

**Syntax:** `(limited-oracle max-calls oracle-tt q1 ... qn out)`

The oracle, but only while the system has made fewer than `max-calls`
calls, a positive integer; after that it does nothing and isn't counted.

```lisp
(qgame::oracle-count
 (first (execute-quantum-program '((limited-oracle 1 oracle-tt 0 1)
                                   (limited-oracle 1 oracle-tt 0 1))
                                 2 '(1 1))))
;; => 1
```

---

## Measurement and Branching

The [usage guide](usage.md#measurement-and-branching) explains how a
measurement splits a run in two.

### `measure`

**Syntax:** `(measure q) <1-branch> (end) <0-branch> (end)`

Measures qubit `q`, and goes on in two systems: one collapsed as if `q` read
1, which runs the 1 branch, and one collapsed as if it read 0, which runs the
0 branch. QGAME doesn't renormalize the two, so each keeps the probability of
having read its value.

```lisp
(mapcar #'qgame::measurement-history
        (execute-quantum-program '((hadamard 0) (measure 0) (end) (end)) 1))
;; => (((0 QGAME::IS 1)) ((0 QGAME::IS 0)))
```

### `end`

**Syntax:** `(end)`

Closes a branch of a measurement. Anywhere else, it does nothing.

```lisp
(map 'list #'tidy
     (qgame::amplitudes (first (execute-quantum-program '((qnot 0) (end)) 1))))
;; => (0 1)
```

### `halt`

**Syntax:** `(halt)`

Stops the system that runs it. The instructions after it don't run.

```lisp
(map 'list #'tidy
     (qgame::amplitudes (first (execute-quantum-program '((qnot 0) (halt) (qnot 0)) 1))))
;; => (0 1)
```

---

## Looking Inside

### `printamps`

**Syntax:** `(printamps)`

Prints the system's vector of amplitudes, with `print`, and changes nothing.

```lisp
(length (execute-quantum-program '((hadamard 0) (printamps)) 1))
;; prints: #(0.7071067811865475d0 0.7071067811865475d0)
;; => 1
```

### `insp`

**Syntax:** `(insp)`

Calls the inspector on the system, and changes nothing. The inspector waits
for input: here it reads SBCL's command to quit from a string. Each
implementation has its own inspector and its own commands.

```lisp
(with-input-from-string (*standard-input* "q")
  (length (execute-quantum-program '((hadamard 0) (insp)) 1)))
;; prints: The object is a STANDARD-OBJECT of type QUANTUM-SYSTEM.
;; prints: 0. NUMBER-OF-QUBITS: 1
;; prints: 1. AMPLITUDES: #(0.7071067811865475d0 0.7071067811865475d0)
;; prints: 2. PRIOR-PROBABILITY: 1
;; prints: 3. ORACLE-COUNT: 0
;; prints: 4. MEASUREMENT-HISTORY: NIL
;; prints: 5. INSTRUCTION-HISTORY: ((HADAMARD 0) (INSP))
;; prints: 6. PROGRAM: ((INSP))
;; prints: 7. QUBIT-NUMBERS: (0)
;; prints: 8. AMPLITUDE-ADDRESS: #(1)
;; prints: >
;; => 1
```

---

## Compressed Gates

### `matrix-gate`

**Syntax:** `(matrix-gate matrix history)`

Applies `matrix`, a square array of size 2<sup>_n_</sup> for a system of
_n_ qubits, to all the system's qubits at once, with qubit _k_ as bit _k_
of its rows and columns; or, when a program has bound `qgame::*all-qubits*`,
to those qubits. `history` is only a record. Gate compression writes these
forms (see the [usage guide](usage.md#gate-compression)), and a program can
too. Here the matrix is a CNOT with qubit 1 as its control:

```lisp
(map 'list #'tidy
     (qgame::amplitudes
      (first (execute-quantum-program
              '((qnot 1)
                (matrix-gate #2A((1 0 0 0) (0 1 0 0) (0 0 0 1) (0 0 1 0)) ()))
              2))))
;; => (0 0 0 1)
```

---

Back to the [QGAME User Manual](index.md)
