# Examples

This page runs some well-known quantum algorithms in QGAME, then Lee
Spector's own example programs, and ends with experiments to try on them.
The examples run in order; the first block defines two helpers, as in the
[usage guide](usage.md#three-helpers).

| Section | Covers |
|---|---|
| [Helpers](#helpers) | Rounding results for display |
| [Deutsch and Jozsa](#deutsch-and-jozsa) | Constant or balanced, for a function of two bits, in one call |
| [Teleportation](#teleportation) | Moving a qubit's state with two measurements and a Bell pair |
| [Lee Spector's Programs](#lee-spectors-programs) | Grover's search, an evolved Grover program, an evolved AND-OR program, and nested branching |
| [Experiments to Try](#experiments-to-try) | Changing the programs and seeing what QGAME makes of them |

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

(defun probabilities-after (program number-of-qubits qubits &optional oracle-table)
  "The rounded probability of measuring each value of QUBITS, the most
significant first, after PROGRAM runs on NUMBER-OF-QUBITS qubits, summed over
all the quantum systems that it leaves."
  (mapcar #'tidy (qgame::multi-qsys-output-probabilities
                  (execute-quantum-program program number-of-qubits oracle-table)
                  qubits)))
```

---

## Deutsch and Jozsa

A function of _n_ bits to one bit is promised to be either constant or
balanced, 0 for exactly half its inputs. A classical program may have to
call it 2<sup>_n_&minus;1</sup>&nbsp;+&nbsp;1 times to tell which; the
Deutsch&ndash;Jozsa algorithm calls it once. Here _n_ is 2: qubits 2 and 1
are the inputs, qubit 2 the most significant, and qubit 0 is the output.
The program puts the inputs into an equal superposition and the output into
&#124;0&#x27E9;&nbsp;&minus;&nbsp;&#124;1&#x27E9;, calls the oracle once, and undoes the
superposition of the inputs. They then read 0 when the function is constant,
and something else when it is balanced.

```lisp
(defparameter *deutsch-jozsa*
  '((qnot 0)
    (hadamard 2)
    (hadamard 1)
    (hadamard 0)
    (oracle oracle-tt 2 1 0)
    (hadamard 2)
    (hadamard 1))
  "The Deutsch-Jozsa algorithm for a function of the two bits on qubits 2 and 1.")

(probabilities-after *deutsch-jozsa* 3 '(2 1) '(1 1 1 1))
;; => (1 0 0 0)

(probabilities-after *deutsch-jozsa* 3 '(2 1) '(0 1 1 0))
;; => (0 0 0 1)
```

Every balanced function of two bits gives one value with certainty, so each
of the eight functions can be a case of its own. The program gets all of
them right, with one call each:

```lisp
(test-quantum-program *deutsch-jozsa*
                      :num-qubits 3
                      :cases '(((0 0 0 0) 0) ((1 1 1 1) 0)
                               ((0 0 1 1) 2) ((1 1 0 0) 2)
                               ((0 1 0 1) 1) ((1 0 1 0) 1)
                               ((0 1 1 0) 3) ((1 0 0 1) 3))
                      :final-measurement-qubits '(2 1)
                      :threshold 0.01)
;; => (0 7.771561172376096d-16 7.771561172376096d-16 1 1)
```

---

## Teleportation

Teleportation moves the state of one qubit onto another, using a Bell pair
that the two share and two measurements. Qubit 0 holds the state to send,
made here by a rotation by the angle _&theta;_; qubits 1 and 2 are the Bell
pair. After a CNOT and a Hadamard, the program measures qubits 1 and 0, and
corrects qubit 2 in the branches: a NOT when qubit 1 read 1, and a phase
flip, Z, when qubit 0 read 1. QGAME has no Z gate, but a Hadamard, a NOT and
a Hadamard make one.

```lisp
(defun teleport (theta &key (correct t))
  "A program that makes the state of a rotation by THETA on qubit 0, teleports
it to qubit 2, and then undoes the rotation on qubit 2, so that qubit 2 ends
at 0 if the state arrived.  Without CORRECT, it leaves out the corrections."
  `((u-theta 0 ,theta)
    (hadamard 1)
    (cnot 1 2)
    (cnot 0 1)
    (hadamard 0)
    (measure 1)
      ,@(when correct '((qnot 2)))
    (end)
    (end)
    (measure 0)
      ,@(when correct '((hadamard 2) (qnot 2) (hadamard 2)))
    (end)
    (end)
    (u-theta 2 ,(- theta))))

(length (execute-quantum-program (teleport (/ pi 3)) 3))
;; => 4
```

The two measurements leave four systems, one for each pair of results, each
with probability one quarter. In every one, undoing the rotation leaves
qubit 2 at 0, so the state arrived whatever the measurements read. Without
the corrections, qubit 2 ends at 0 only half the time:

```lisp
(probabilities-after (teleport (/ pi 3)) 3 '(2))
;; => (1 0)

(probabilities-after (teleport (/ pi 3) :correct nil) 3 '(2))
;; => (0.5 0.5)
```

---

## Lee Spector's Programs

Spector's examples are four functions of `qgame`, which run his programs
through `test-quantum-program` and take an optional level of debugging. His
[notes](spector-notes.md#examples) give their code.

### Grover's Search

Grover's algorithm finds the one marked item in an unsorted database in
about &radic;_N_ calls, where a classical search needs about _N_. For four
items, one call is enough. In this form of it, which Spector credits to Herb
Bernstein, the database is the oracle's truth table, with a 1 at the marked
item, and qubits 2 and 1 end holding the item's number. The four cases mark
each item in turn:

```lisp
(qgame::test-herbs-grover 2)
;; prints: ---
;; prints: Case:((1 0 0 0) 0), Error:0.00000
;; prints: ---
;; prints: Case:((0 1 0 0) 1), Error:0.00000
;; prints: ---
;; prints: Case:((0 0 1 0) 2), Error:0.00000
;; prints: ---
;; prints: Case:((0 0 0 1) 3), Error:0.00000
;; prints: Misses:0
;; prints: Max error:6.661338147750939d-16
;; prints: Average error:6.661338147750939d-16
;; prints: Max expected oracles:1
;; prints: Average expected oracles:1.0
;; => (0 6.661338147750939d-16 6.661338147750939d-16 1 1)
```

### An Evolved Grover Program

Spector's genetic programming system evolved another program for the same
problem. It uses U2 and CPHASE, and reads the answer on qubits 1 and 0. Its
angles are written as decimals, which SBCL reads as single floats by
default, so its errors are those of single-float rounding (see
[Precision](usage.md#precision)):

```lisp
(qgame::test-evolved-grover 1)
;; prints: Misses:0
;; prints: Max error:5.2620472090758597d-8
;; prints: Average error:5.262047192422514d-8
;; prints: Max expected oracles:1
;; prints: Average expected oracles:1.0
;; => (0 5.2620472090758597d-8 5.262047192422514d-8 1 1)
```

### An Evolved AND-OR Program

For a function _f_ of two bits, this evolved program finds whether
(_f_(00) OR _f_(01)) AND (_f_(10) OR _f_(11)), on all sixteen truth tables.
It measures in mid-run and halts in one branch. It doesn't always succeed,
but it is right with a probability of more than one half in every case,
which is what the threshold of 0.48 asks; and it calls the oracle once, an
expected count that single-float rounding puts just below 1:

```lisp
(qgame::test-evolved-and-or 1)
;; prints: Misses:0
;; prints: Max error:0.28601781800273784d0
;; prints: Average error:0.22430963513391222d0
;; prints: Max expected oracles:0.9999999810596489d0
;; prints: Average expected oracles:0.9999999456195257d0
;; => (0 0.28601781800273784d0 0.22430963513391222d0 0.9999999810596489d0
;; =>  0.9999999456195257d0)
```

### Nested Branching

`qgame::test-branching` measures qubit 0, and then, in each branch, measures
another qubit, leaving four systems. It then calls the inspector on them,
which waits for input. Run through `execute-quantum-program` instead, the
same program shows the four paths and their probabilities:

```lisp
(defparameter *branching*
  '((hadamard 0)
    (measure 0)
      (hadamard 1)
      (measure 1)
      (end)
      (end)
    (end)
      (hadamard 2)
      (measure 2)
      (end)
      (end)
    (end))
  "The program of Spector's test-branching.")

(mapcar (lambda (system)
          (list (qgame::measurement-history system)
                (tidy (qgame::prior-probability system))))
        (execute-quantum-program *branching* 3))
;; => ((((0 QGAME::IS 1) (1 QGAME::IS 1)) 0.25) (((0 QGAME::IS 1) (1 QGAME::IS 0)) 0.25)
;; =>  (((0 QGAME::IS 0) (2 QGAME::IS 1)) 0.25) (((0 QGAME::IS 0) (2 QGAME::IS 0)) 0.25))
```

---

## Experiments to Try

Herb Bernstein's Grover program, as Spector's function runs it, is a good
place to start. Here it is as a variable, with the cases:

```lisp
(defparameter *grover*
  `((hadamard 2)
    (hadamard 1)
    (u-theta 0 ,(/ pi 4))
    (oracle oracle-tt 2 1 0)
    (hadamard 2)
    (cnot 2 1)
    (hadamard 2)
    (u-theta 2 ,(/ pi 2))
    (u-theta 1 ,(/ pi 2)))
  "Herb Bernstein's form of Grover's search of four items, from Spector's examples.")

(defparameter *one-marked-item*
  '(((1 0 0 0) 0) ((0 1 0 0) 1) ((0 0 1 0) 2) ((0 0 0 1) 3))
  "The four cases of one marked item among four.")

(defun score (program &key (threshold 0.48) (qubits '(2 1)))
  "The misses and the largest error of PROGRAM on the four cases."
  (let ((result (test-quantum-program program
                                      :num-qubits 3
                                      :cases *one-marked-item*
                                      :final-measurement-qubits qubits
                                      :threshold threshold)))
    (list (first result) (tidy (second result)))))

(score *grover*)
;; => (0 0)
```

**Make the threshold zero.** The errors are rounding, but they are greater
than zero, so every case becomes a miss:

```lisp
(score *grover* :threshold 0)
;; => (4 0)
```

**Read the qubits in the other order.** Items 1 and 2 swap, and those two
cases fail:

```lisp
(score *grover* :qubits '(1 2))
;; => (2 1)
```

**Change an angle.** The rotation of qubit 0 by &pi;/4 sets up the oracle's
output qubit. With &pi;/8 instead, the search still finds the item more often
than not, but not always:

```lisp
(score (subst (/ pi 8) (/ pi 4) *grover*))
;; => (0 0.1098)
```

**Give the angles as single floats.** The results lose precision, though
they still round to the same:

```lisp
(score (subst 0.7853982 (/ pi 4) (subst 1.5707964 (/ pi 2) *grover*)))
;; => (0 0)

(< 1d-10 (second (test-quantum-program
                  (subst 0.7853982 (/ pi 4) (subst 1.5707964 (/ pi 2) *grover*))
                  :num-qubits 3
                  :cases *one-marked-item*
                  :final-measurement-qubits '(2 1)
                  :threshold 0.48)))
;; => T
```

**Compress it.** The gates before and after the oracle become two matrices,
and the program scores the same:

```lisp
(defparameter *compressed-grover*
  (let ((qgame::*number-of-qubits* 3))
    (qgame::compress-gates *grover*))
  "Herb Bernstein's Grover program, compressed.")

(mapcar #'first *compressed-grover*)
;; => (QGAME::MATRIX-GATE ORACLE QGAME::MATRIX-GATE)

(score *compressed-grover*)
;; => (0 0)
```

**Limit the oracle.** With a limit of no calls, the oracle never acts, and
the program can only guess, right a quarter of the time:

```lisp
(score (subst '(limited-oracle 0 oracle-tt 2 1 0) '(oracle oracle-tt 2 1 0) *grover*
              :test #'equal))
;; => (4 0.75)
```

---

Back to the [QGAME User Manual](index.md)
