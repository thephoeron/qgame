# API Reference

The package `qgame` exports five names, and each has an entry on this page.
Programs often reach for some of QGAME's unexported functions and variables
too: the accessors of a quantum system, the functions that sum
probabilities, the gates as functions, gate compression, and Lee Spector's
example programs. Those have entries below the exported ones, marked as
unexported and written with `qgame::`. They are QGAME's internals, so they
can change without notice.

The examples run in order in a fresh package that uses `common-lisp` and
`qgame`, and give what is shown on SBCL 2.7.0. The instructions of a program
are described in the [gate reference](gate-reference.md).

| Section | Entries |
|---|---|
| [Exported](#exported) | `*qgame-version*`, `quantum-system`, `run-qsys`, `execute-quantum-program`, `test-quantum-program` |
| [The Quantum System (Unexported)](#the-quantum-system-unexported) | `number-of-qubits`, `amplitudes`, `prior-probability`, `oracle-count`, `measurement-history`, `instruction-history`, `program`, `qubit-numbers`, `amplitude-address` |
| [Probabilities (Unexported)](#probabilities-unexported) | `qc-output-probabilities`, `multi-qsys-output-probabilities`, `expected-oracles` |
| [Gates as Functions (Unexported)](#gates-as-functions-unexported) | the 18 instructions, `apply-operator`, `binary-operator-matrix` |
| [Gate Compression (Unexported)](#gate-compression-unexported) | `*number-of-qubits*`, `*all-qubits*`, `*max-depth-for-compression*`, `*max-depth-for-history*`, `*uncompressible*`, `compress-gates`, `thoroughly-compress-gates`, `check-unitarity`, `expand-gate-form`, `expand-matrix` |
| [Lee Spector's Examples (Unexported)](#lee-spectors-examples-unexported) | `test-branching`, `test-herbs-grover`, `test-evolved-grover`, `test-evolved-and-or` |

---

## Exported

### `*qgame-version*`

**Kind:** variable.

The version of QGAME, a string, as its ASDF system gives it.

```lisp
*qgame-version*
;; => "1.4.0"
```

### `quantum-system`

**Kind:** class. **Initargs:** `:number-of-qubits`, `:amplitudes`,
`:prior-probability`, `:oracle-count`, `:measurement-history`,
`:instruction-history`, `:program`

A register of qubits with its amplitudes, the program it has yet to run, and
the record of how it got where it is. `:number-of-qubits` is required.
Without `:amplitudes`, a new system starts in the state &#124;0...0&#x27E9;, with
a vector of 2<sup>_n_</sup> long floats; with them, it starts in the state
they give, and QGAME changes that vector in place. `:prior-probability`
defaults to 1, `:oracle-count` to 0, and the rest to the empty list. The
slots' accessors aren't exported; they are listed
[below](#the-quantum-system-unexported).

```lisp
(qgame::amplitudes (make-instance 'quantum-system :number-of-qubits 2))
;; => #(1.0d0 0.0d0 0.0d0 0.0d0)
```

### `run-qsys`

**Kind:** function. **Syntax:** `(run-qsys qsys)`

Runs the program of the quantum system `qsys` and returns a list of the
systems it ends in, the system itself among them when the program doesn't
measure. It changes `qsys`. A system stops when its program is done, when it
runs `(halt)`, or when its prior probability is zero: so a branch that can't
happen runs nothing. Here qubit 0 can't read 1, so the 1 branch never runs
its NOT:

```lisp
(mapcar #'qgame::instruction-history
        (run-qsys (make-instance 'quantum-system
                                 :number-of-qubits 2
                                 :program '((measure 0) (qnot 1) (end) (end)))))
;; => (((MEASURE 0)) ((MEASURE 0)))
```

### `execute-quantum-program`

**Kind:** function. **Syntax:** `(execute-quantum-program pgm num-qubits &optional oracle-tt)`

Runs the program `pgm` on a new system of `num-qubits` qubits, starting from
&#124;0...0&#x27E9;, and returns the list of systems it ends in, as `run-qsys`
does. `oracle-tt`, a truth table, replaces the symbol `oracle-tt` in the
program's `oracle` and `limited-oracle` forms first. The program's
instructions, and that symbol, can be of any package.

```lisp
(qgame::oracle-count
 (first (execute-quantum-program '((oracle oracle-tt 0 1)) 2 '(0 1))))
;; => 1
```

### `test-quantum-program`

**Kind:** function. **Syntax:** `(test-quantum-program pgm &key num-qubits cases final-measurement-qubits threshold inspect debug)`

Runs the program `pgm` on `num-qubits` qubits once for each of `cases`, a
list of lists of a truth table and the value that the program should leave
on `final-measurement-qubits`, which are listed the most significant first.
It returns a list of five numbers: the misses, the cases whose error is
greater than `threshold`; the largest error; the average error; the largest
expected number of oracle calls; and the average expected number of oracle
calls. The error of a case is the probability of measuring anything but its
value. `debug`, 0 by default, prints the totals when it is 1 and the error
of each case as well when it is 2; `inspect`, when true, calls the inspector
on the list of systems that each case leaves. The
[usage guide](usage.md#reading-results) has an example of each.

```lisp
(test-quantum-program '((qnot 0))
                      :num-qubits 1
                      :cases '((() 1))
                      :final-measurement-qubits '(0)
                      :threshold 0)
;; => (0 0 0.0d0 0 0)
```

---

## The Quantum System (Unexported)

The slots of a `quantum-system` have these accessors, all of them setf-able.

| Accessor | Initarg | Holds |
|---|---|---|
| `qgame::number-of-qubits` | `:number-of-qubits` | The number of qubits, _n_ |
| `qgame::amplitudes` | `:amplitudes` | A vector of the 2<sup>_n_</sup> amplitudes, where qubit _k_ is bit _k_ of an amplitude's index |
| `qgame::prior-probability` | `:prior-probability` | The probability of having reached this system, after the measurements that led to it |
| `qgame::oracle-count` | `:oracle-count` | The number of oracle calls in this system's history |
| `qgame::measurement-history` | `:measurement-history` | A list of the measurements that led to this system, each a list of a qubit, `qgame::is` and the value read |
| `qgame::instruction-history` | `:instruction-history` | A list of the instructions this system ran, measurements included |
| `qgame::program` | `:program` | The instructions this system has yet to run |
| `qgame::qubit-numbers` | none | The qubits' numbers, from 0 to _n_&minus;1 |
| `qgame::amplitude-address` | none | A register that QGAME uses as it loops over the qubits |

```lisp
(let ((system (second (execute-quantum-program '((hadamard 0) (measure 0) (end) (end)) 1))))
  (list (qgame::measurement-history system)
        (qgame::instruction-history system)
        (qgame::qubit-numbers system)))
;; => (((0 QGAME::IS 0)) ((HADAMARD 0) (MEASURE 0)) (0))
```

---

## Probabilities (Unexported)

### `qgame::qc-output-probabilities`

**Kind:** function. **Syntax:** `(qgame::qc-output-probabilities qsys qubits)`

A list of the probabilities of reading each value of `qubits` in the system
`qsys`, in binary order with the first of `qubits` the most significant.
For a collapsed system, they add up to its prior probability.

```lisp
(qgame::qc-output-probabilities
 (first (execute-quantum-program '((qnot 1)) 2))
 '(1 0))
;; => (0.0d0 0.0d0 1.0d0 0.0d0)
```

### `qgame::multi-qsys-output-probabilities`

**Kind:** function. **Syntax:** `(qgame::multi-qsys-output-probabilities qsys-list qubits)`

The same, summed over the systems of `qsys-list`, such as all those a
program ends in. `test-quantum-program` scores a case with it.

```lisp
(qgame::multi-qsys-output-probabilities
 (execute-quantum-program '((qnot 1) (measure 1) (end) (end)) 2)
 '(1 0))
;; => (0.0d0 0.0d0 1.0d0 0.0d0)
```

### `qgame::expected-oracles`

**Kind:** function. **Syntax:** `(qgame::expected-oracles qsys-list)`

The expected number of oracle calls over the systems of `qsys-list`: each
system's count of calls, weighed by its prior probability.

```lisp
(qgame::expected-oracles
 (execute-quantum-program '((oracle oracle-tt 0 1) (oracle oracle-tt 0 1)) 2 '(0 0)))
;; => 2
```

---

## Gates as Functions (Unexported)

Each of the 18 instructions is a function of `qgame` whose first argument is
a quantum system and whose other arguments are those of its form, except
`measure`, which `run-qsys` handles itself. A gate changes the system's
amplitudes in place and returns the system. The
[gate reference](gate-reference.md) has an entry for each.

```lisp
(qgame::amplitudes
 (qgame::qnot (make-instance 'quantum-system :number-of-qubits 1) 0))
;; => #(0.0d0 1.0d0)
```

### `qgame::apply-operator`

**Kind:** function. **Syntax:** `(qgame::apply-operator qsys operator qubits)`

Applies `operator`, a square array of size 2<sup>_m_</sup>, to the _m_
`qubits` of the system `qsys`, the first of them the most significant bit of
the operator's rows and columns, and returns the system. Every gate is a call
to it. It signals an error, and changes nothing, when a qubit is named more
than once.

```lisp
(qgame::amplitudes
 (qgame::apply-operator (make-instance 'quantum-system :number-of-qubits 2)
                        #2A((0 1) (1 0))
                        '(1)))
;; => #(0.0d0 0.0d0 1.0d0 0.0d0)
```

### `qgame::binary-operator-matrix`

**Kind:** function. **Syntax:** `(qgame::binary-operator-matrix tt-right-column)`

The matrix of the oracle for the truth table `tt-right-column`: for each row
of the table, the identity on the output qubit when the row's value is 0,
and NOT when it is 1.

```lisp
(qgame::binary-operator-matrix '(0 1))
;; => #2A((1 0 0 0) (0 1 0 0) (0 0 0 1) (0 0 1 0))
```

---

## Gate Compression (Unexported)

These come from Spector's file `gate-compression.lisp`. The
[usage guide](usage.md#gate-compression) shows how they work together.

### `qgame::*number-of-qubits*`

**Kind:** variable, unbound until a program sets it.

The number of qubits of the system for which programs are compressed. Bind
it before any compression, which signals an error when it is unbound.

```lisp
(qgame::compress-gates '((hadamard 0) (hadamard 0)))
;; signals unbound-variable
```

### `qgame::*all-qubits*`

**Kind:** variable, unbound unless a program binds it.

When bound, the qubits that a `matrix-gate` form applies its matrix to, as a
list from 0 up. When unbound, a `matrix-gate` form uses all the qubits of the
system that runs it.

### `qgame::*max-depth-for-compression*`

**Kind:** variable. **Default:** 5

A run of gates whose forms are nested deeper than this is left uncompressed.

### `qgame::*max-depth-for-history*`

**Kind:** variable. **Default:** 5

A history nested deeper than this is replaced by the symbol `qgame::too-deep`
in the `matrix-gate` form.

### `qgame::*uncompressible*`

**Kind:** variable.

The instructions that are never compressed.

```lisp
qgame::*uncompressible*
;; => (QGAME::ORACLE QGAME::LIMITED-ORACLE QGAME::MEASURE QGAME::END QGAME::HALT
;; =>  QGAME::PRINTAMPS QGAME::INSP)
```

### `qgame::compress-gates`

**Kind:** function. **Syntax:** `(qgame::compress-gates program)`

A copy of `program` with each run of two or more compressible gates replaced
by one `(matrix-gate matrix history)` form, whose matrix is the product of
theirs. A single gate stays as it is.

```lisp
(let ((qgame::*number-of-qubits* 1))
  (qgame::compress-gates '((hadamard 0))))
;; => ((HADAMARD 0))

(let ((qgame::*number-of-qubits* 1))
  (mapcar #'first (qgame::compress-gates '((hadamard 0) (hadamard 0)))))
;; => (QGAME::MATRIX-GATE)
```

### `qgame::thoroughly-compress-gates`

**Kind:** function. **Syntax:** `(qgame::thoroughly-compress-gates program)`

The same, but a single gate is replaced too.

```lisp
(let ((qgame::*number-of-qubits* 1))
  (mapcar #'first (qgame::thoroughly-compress-gates '((hadamard 0)))))
;; => (QGAME::MATRIX-GATE)
```

### `qgame::check-unitarity`

**Kind:** function. **Syntax:** `(qgame::check-unitarity m)`

The sum of the absolute differences between the elements of _m_ times its
conjugate transpose and those of the identity: zero for a unitary matrix.
Compression leaves a run uncompressed when this is above 10<sup>-10</sup>.

```lisp
(qgame::check-unitarity #2A((0 1) (1 0)))
;; => 0

(qgame::check-unitarity #2A((1 1) (0 1)))
;; => 3
```

### `qgame::expand-gate-form`

**Kind:** function. **Syntax:** `(qgame::expand-gate-form gate-form)`

The matrix, of size 2<sup>`*number-of-qubits*`</sup>, that the gate form
`gate-form` applies to the whole system, with qubit _k_ as bit _k_ of its
rows and columns. It signals an error for an oracle, a form of measurement
or any other form that isn't a gate.

```lisp
(let ((qgame::*number-of-qubits* 2))
  (qgame::expand-gate-form '(cnot 1 0)))
;; => #2A((1 0 0 0) (0 1 0 0) (0 0 0 1) (0 0 1 0))

(let ((qgame::*number-of-qubits* 1))
  (qgame::expand-gate-form '(measure 0)))
;; signals error
```

### `qgame::expand-matrix`

**Kind:** function. **Syntax:** `(qgame::expand-matrix gate targets)`

The matrix, of size 2<sup>`*number-of-qubits*`</sup>, that applies the
matrix `gate` to the qubits `targets`, the first of them the most
significant, and leaves the others alone.

```lisp
(let ((qgame::*number-of-qubits* 2))
  (qgame::expand-matrix #2A((0 1) (1 0)) '(1)))
;; => #2A((0 0 1 0) (0 0 0 1) (1 0 0 0) (0 1 0 0))
```

---

## Lee Spector's Examples (Unexported)

Four functions of `qgame` run Spector's example programs through
`test-quantum-program` and return its list of five numbers. Each takes an
optional level of debugging, 0 by default, which it passes on. The
[Examples](examples.md#lee-spectors-programs) page runs them and explains
the programs.

- `qgame::test-branching`: two levels of nested measurement that leave four
  systems. It calls the inspector, so it waits for input.
- `qgame::test-herbs-grover`: Herb Bernstein's form of Grover's search of
  a database of four items, on each of the four cases of one marked item.
- `qgame::test-evolved-grover`: a program for the same problem, evolved by
  genetic programming.
- `qgame::test-evolved-and-or`: an evolved program that finds whether
  (f(00) OR f(01)) AND (f(10) OR f(11)) for a function _f_ of two bits, on
  all sixteen truth tables.

```lisp
(qgame::test-herbs-grover)
;; => (0 6.661338147750939d-16 6.661338147750939d-16 1 1)
```

The rest of QGAME's functions, such as `qgame::force-to` and
`qgame::without-if-branch`, are the machinery of the functions above, and
`qgame::*post-oracle-measurements*` is a variable from Spector's sources that
nothing uses. This page doesn't describe them.

---

Back to the [QGAME User Manual](index.md)
