# Usage Guide

This guide shows how to write a QGAME program, run it, and read what it
gives back. The examples run in order, and the first one defines three
helpers that the rest use to round the results, so that they read easily.

| Section | Covers |
|---|---|
| [Three Helpers](#three-helpers) | Rounding amplitudes and probabilities for display |
| [Writing a Program](#writing-a-program) | Forms, quoting, computed angles, packages and gates of your own |
| [Running a Program](#running-a-program) | `execute-quantum-program`, `run-qsys` and the quantum systems they return |
| [The Order of Qubits](#the-order-of-qubits) | Which qubit is which bit, in amplitudes, gates, oracles and measurements |
| [Reading Results](#reading-results) | `test-quantum-program`, its cases and its five numbers |
| [Oracles](#oracles) | Truth tables, `ORACLE-TT`, limited oracles and counting calls |
| [Measurement and Branching](#measurement-and-branching) | `MEASURE`, `END` and `HALT`, and the systems a measurement leaves |
| [Precision](#precision) | Long floats, and why angles should be long floats too |
| [Gate Compression](#gate-compression) | Turning a run of gates into one matrix |
| [Errors](#errors) | What QGAME refuses |

---

## Three Helpers

QGAME computes with floating-point numbers, so an amplitude of
1/&radic;2 comes back as `0.7071067811865475d0`, and a probability of
one half as `0.4999999999999999d0`. These helpers round each number to four
decimal places, give an integer when that is what it rounds to, and drop an
imaginary part that rounds to zero. They read the amplitudes of a system with
its accessor `qgame::amplitudes`, which `qgame` doesn't export.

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

(defun amplitudes-after (program number-of-qubits &optional oracle-table)
  "The rounded amplitudes of each quantum system that PROGRAM leaves when it
runs on NUMBER-OF-QUBITS qubits, one list for each system."
  (mapcar (lambda (system) (map 'list #'tidy (qgame::amplitudes system)))
          (execute-quantum-program program number-of-qubits oracle-table)))

(defun probabilities-after (program number-of-qubits qubits &optional oracle-table)
  "The rounded probability of measuring each value of QUBITS, the most
significant first, after PROGRAM runs on NUMBER-OF-QUBITS qubits, summed over
all the quantum systems that it leaves."
  (mapcar #'tidy (qgame::multi-qsys-output-probabilities
                  (execute-quantum-program program number-of-qubits oracle-table)
                  qubits)))

(tidy 0.7071067811865475d0)
;; => 0.7071
```

---

## Writing a Program

A program is a list of forms. Each form names an instruction, then the
qubits it acts on, numbered from 0, then any parameters, such as an angle. The
[gate reference](gate-reference.md) lists all 18 instructions. Every system
starts in the state |00...0&#x27E9;, with all its qubits 0.

```lisp
(amplitudes-after '((hadamard 0)) 1)
;; => ((0.7071 0.7071))

(amplitudes-after '((hadamard 0) (cnot 0 1)) 2)
;; => ((0.7071 0 0 0.7071))
```

The second program makes a Bell pair: qubits 0 and 1 are both 0 or both 1,
each with probability one half.

A program is data, so an angle that has to be computed goes in with a
backquote:

```lisp
(amplitudes-after `((u-theta 0 ,(/ pi 3))) 1)
;; => ((0.5 -0.866))
```

A program can be written in any package, and its instructions need no
prefix: QGAME matches them to its own by name. A symbol that has a function
of its own is the exception. QGAME calls that function with the quantum
system and the rest of the form, and goes on with the system it returns, so a
program can use gates of its own:

```lisp
(defun flip-both (system a b)
  "A gate of this page's own: NOT on qubits A and B."
  (qgame::qnot (qgame::qnot system a) b))

(amplitudes-after '((flip-both 0 1)) 2)
;; => ((0 0 0 1))
```

---

## Running a Program

`execute-quantum-program` runs a program on a given number of qubits and
returns a list of the quantum systems it ends in: one, unless the program
measures a qubit. Its third argument is the truth table that replaces
`oracle-tt`, described under [Oracles](#oracles).

```lisp
(length (execute-quantum-program '((hadamard 0) (cnot 0 1)) 2))
;; => 1

(typep (first (execute-quantum-program '((hadamard 0)) 1)) 'quantum-system)
;; => T
```

A quantum system records how it got where it is: the instructions it ran,
the measurements it made, the oracle calls, and its probability. Its
accessors aren't exported; the [API reference](api-reference.md#the-quantum-system-unexported)
lists them.

```lisp
(let ((system (first (execute-quantum-program '((hadamard 0) (cnot 0 1)) 2))))
  (values (qgame::number-of-qubits system)
          (qgame::instruction-history system)
          (qgame::prior-probability system)))
;; => 2, ((HADAMARD 0) (CNOT 0 1)), 1
```

To start from another state, make the system yourself, with the program and
the amplitudes it starts with, and run it with `run-qsys`. QGAME changes the
vector of amplitudes in place.

```lisp
(let ((system (make-instance 'quantum-system
                             :number-of-qubits 1
                             :amplitudes (vector 0 1)
                             :program '((hadamard 0)))))
  (map 'list #'tidy (qgame::amplitudes (first (run-qsys system)))))
;; => (0.7071 -0.7071)
```

---

## The Order of Qubits

QGAME keeps the amplitudes of a system of _n_ qubits in a vector of
2<sup>_n_</sup> numbers. Qubit _k_ is bit _k_ of an amplitude's index, so
qubit 0 is the least significant bit. A NOT on qubit 1 of two qubits moves
the amplitude from index 0 to index 2:

```lisp
(amplitudes-after '((qnot 1)) 2)
;; => ((0 0 1 0))
```

A gate on several qubits treats the first one named as the most significant
bit of its own matrix. In `(cnot 1 0)`, qubit 1 is the control and qubit 0
the target, and the other way round in `(cnot 0 1)`:

```lisp
(amplitudes-after '((qnot 1) (cnot 1 0)) 2)
;; => ((0 0 0 1))

(amplitudes-after '((qnot 1) (cnot 0 1)) 2)
;; => ((0 0 1 0))
```

The qubits whose value is measured at the end are listed the same way, the
most significant first. After a NOT on qubit 1, reading qubits 1 and 0 gives
the value 2, and reading qubits 0 and 1 gives 1:

```lisp
(probabilities-after '((qnot 1)) 2 '(1 0))
;; => (0 0 1 0)

(probabilities-after '((qnot 1)) 2 '(0 1))
;; => (0 1 0 0)
```

An oracle's inputs are listed the same way too: the first is the most
significant bit of the row of the truth table.

---

## Reading Results

`test-quantum-program` runs a program once for each case and scores it. Its
keyword arguments are:

- `:num-qubits`, the number of qubits;
- `:cases`, a list of cases, each a list of an oracle's truth table and the
  value that the program should leave on the final measurement qubits;
- `:final-measurement-qubits`, the qubits that give that value, the most
  significant first;
- `:threshold`, the largest error that doesn't count as a miss;
- `:debug`, 0 by default, 1 to print the totals, or 2 to print the error of
  each case as well;
- `:inspect`, which calls the inspector once for each case, on the list of
  the systems it leaves, when true.

The error of a case is the probability of measuring anything other than the
value the case asks for. `test-quantum-program` returns a list of five
numbers:

1. the number of misses, the cases whose error is greater than the threshold;
2. the largest error of any case;
3. the average error over the cases;
4. the largest expected number of oracle calls in any case;
5. the average expected number of oracle calls over the cases.

A Bell pair, read on qubits 1 and 0, gives the value 3 half the time, so a
case that asks for 3 has an error of one half. A program with no oracle still
needs a case, and an empty truth table does:

```lisp
(test-quantum-program '((hadamard 0) (cnot 0 1))
                      :num-qubits 2
                      :cases '((() 3))
                      :final-measurement-qubits '(1 0)
                      :threshold 0.1
                      :debug 2)
;; prints: ---
;; prints: Case:(NIL 3), Error:0.50000
;; prints: Misses:1
;; prints: Max error:0.5000000000000001d0
;; prints: Average error:0.5000000000000001d0
;; prints: Max expected oracles:0
;; prints: Average expected oracles:0.0
;; => (1 0.5000000000000001d0 0.5000000000000001d0 0 0)
```

Leave `:inspect` off in code that runs unattended, since the inspector waits
for input.

---

## Oracles

An oracle stands for a function from _n_ bits to one bit, whose property a
program has to find with as few calls as it can. The form
`(oracle oracle-tt q1 ... qn out)` names the _n_ input qubits, the most
significant first, and the output qubit. Before the program runs,
`oracle-tt` is replaced by the case's truth table: the right-hand column of
the function's truth table, a list of 2<sup>_n_</sup> bits, with the rows in
binary order of the inputs. Wherever the table has a 1, the oracle applies a
NOT to the output qubit.

The table `(0 1)` is the function that returns its input. With qubit 0 set to
1, the oracle sets qubit 1:

```lisp
(amplitudes-after '((qnot 0) (oracle oracle-tt 0 1)) 2 '(0 1))
;; => ((0 0 0 1))
```

`execute-quantum-program` takes the table as its third argument, and
`test-quantum-program` takes one from each case. Every call is counted, and
`qgame::expected-oracles` gives the expected number of calls over the systems
a program leaves:

```lisp
(qgame::expected-oracles
 (execute-quantum-program '((oracle oracle-tt 0 1) (oracle oracle-tt 0 1)) 2 '(1 1)))
;; => 2
```

`(limited-oracle max-calls oracle-tt q1 ... qn out)` is an oracle that does
nothing once the system has made `max-calls` calls. Spector used it to hold
evolved programs to a budget of calls. Here the second call is over the limit
of one, so the output qubit is flipped once:

```lisp
(amplitudes-after '((limited-oracle 1 oracle-tt 0 1)
                    (limited-oracle 1 oracle-tt 0 1))
                  2 '(1 1))
;; => ((0 0 1 0))
```

---

## Measurement and Branching

A program can measure a qubit in the middle of a run, and do one thing when
it reads 1 and another when it reads 0:

```text
(measure q) <1-branch> (end) <0-branch> (end)
```

QGAME follows both branches. It makes two copies of the system, collapses one
as if it had read 1 and the other as if it had read 0, and runs the rest of
the program on each, without the branch that doesn't apply. The result is a
list of systems, the 1 branch first. QGAME doesn't renormalize a collapsed
system: its amplitudes keep the probability of the path that led to it, which
is also its `qgame::prior-probability`.

```lisp
(amplitudes-after '((hadamard 0) (measure 0) (end) (end)) 1)
;; => ((0 0.7071) (0.7071 0))

(mapcar (lambda (system)
          (list (qgame::measurement-history system)
                (tidy (qgame::prior-probability system))))
        (execute-quantum-program '((hadamard 0) (measure 0) (end) (end)) 1))
;; => ((((0 QGAME::IS 1)) 0.5) (((0 QGAME::IS 0)) 0.5))
```

The instructions between `(measure 0)` and the first `(end)` run only in the
1 branch, and those between the two `(end)` forms only in the 0 branch.
Here a NOT on qubit 1 copies the result of the measurement:

```lisp
(amplitudes-after '((hadamard 0) (measure 0) (qnot 1) (end) (end)) 2)
;; => ((0 0 0 0.7071) (0.7071 0 0 0))
```

Measurements nest inside the branches of others. Without its second `(end)`,
the 1 branch stops at the first `(end)`, and the 0 branch runs to the end of
the program; without either, there is no 0 branch, and that system stops at
the measurement. An `(end)` that closes no measurement does nothing. `(halt)`
stops the system that runs it, and only that one:

```lisp
(amplitudes-after '((hadamard 0) (measure 0) (halt) (end) (end) (qnot 1)) 2)
;; => ((0 0.7071 0 0) (0 0 0.7071 0))
```

At the end, `test-quantum-program` and `qgame::multi-qsys-output-probabilities`
add up the probabilities of the final measurement over all the systems, and
the expected number of oracle calls weighs each system by its
`qgame::prior-probability`.

---

## Precision

QGAME keeps amplitudes as long floats, which on SBCL are double floats. It
doesn't convert the angles that its gates are given, so a gate given a single
float computes its cosine and sine in single precision. Give angles as long
floats, as Spector's [notes](spector-notes.md) advise: write `0.1d0` or
`0.1l0`, or compute them from `pi`, which is a long float.

```lisp
(let ((single (amplitudes-after '((u-theta 0 0.1)) 1))
      (long (amplitudes-after '((u-theta 0 0.1d0)) 1)))
  (equal single long))
;; => T

(let ((single (qgame::amplitudes (first (execute-quantum-program '((u-theta 0 0.1)) 1))))
      (long (qgame::amplitudes (first (execute-quantum-program '((u-theta 0 0.1d0)) 1)))))
  (< 1d-10 (abs (- (aref single 0) (aref long 0)))))
;; => T
```

Rounded to four places, the two agree; to ten, they don't. On CLISP, whose
float contagion goes to the less precise format by default, a single-float
angle makes the amplitudes single floats too.

---

## Gate Compression

Gate compression, from Spector's file `gate-compression.lisp`, multiplies a
run of gates into one matrix and replaces the run with a single
`(matrix-gate matrix history)` form. Bind `qgame::*number-of-qubits*` to the
number of qubits first: the matrices are that size.

- `qgame::compress-gates` replaces each run of two or more gates, and leaves
  single gates alone.
- `qgame::thoroughly-compress-gates` replaces single gates too.
- Oracles, `measure`, `end`, `halt`, `printamps` and `insp` are never
  compressed, and stay where they are.
- A run whose product isn't unitary to within 10<sup>-10</sup>, as
  `qgame::check-unitarity` measures it, is left as it is, and so is a run
  nested deeper than `qgame::*max-depth-for-compression*`.

```lisp
(defparameter *bell-measured*
  '((hadamard 0) (cnot 0 1) (measure 1) (end) (end))
  "A Bell pair, then a measurement of qubit 1.")

(defparameter *compressed*
  (let ((qgame::*number-of-qubits* 2))
    (qgame::compress-gates *bell-measured*))
  "The same program, compressed.")

(mapcar #'first *compressed*)
;; => (QGAME::MATRIX-GATE MEASURE END END)
```

The first form is QGAME's own `matrix-gate`; the rest keep the page's own
symbols. The third element of a `matrix-gate` form records the gates it
replaces, and the compressed program gives what the original gives:

```lisp
(third (first *compressed*))
;; => ((HADAMARD 0) (CNOT 0 1))

(equal (amplitudes-after *compressed* 2) (amplitudes-after *bell-measured* 2))
;; => T

(< (qgame::check-unitarity (second (first *compressed*))) 1d-10)
;; => T
```

A `matrix-gate` form applies its matrix to all the qubits of the system that
runs it, with qubit _k_ as bit _k_ of the matrix's rows and columns. When a
program binds `qgame::*all-qubits*`, it applies the matrix to those qubits
instead.

---

## Errors

A gate that names one qubit more than once signals an error and changes
nothing, since no gate can act on one qubit as two. So does an oracle, and
so does compressing such a gate:

```lisp
(execute-quantum-program '((cnot 0 0)) 1)
;; signals error

(let ((qgame::*number-of-qubits* 2))
  (qgame::compress-gates '((cnot 1 1) (hadamard 0))))
;; signals error
```

A form whose name is neither one of QGAME's instructions nor a function
signals an `undefined-function` error:

```lisp
(execute-quantum-program '((teleport 0 1)) 2)
;; signals undefined-function
```

---

Back to the [QGAME User Manual](index.md)
