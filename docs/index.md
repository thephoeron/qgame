# QGAME User Manual

QGAME, the Quantum Gate And Measurement Emulator, is Lee Spector's simulator
of quantum computers, written in Common Lisp. It runs a program of quantum
gates on an ordinary computer and reports with what probability each answer
would be measured. Spector built it for a genetic programming system, to
evolve new quantum algorithms, so it runs each program against a list of
oracles and counts how often the program gets the wrong answer. It serves
just as well for programs written by hand.

QGAME is Lee Spector's work, and accompanies his book _Automatic Quantum
Computer Programming: A Genetic Programming Approach_ (Kluwer Academic
Publishers, 2004), which includes its source code as an appendix. This
repository is kept as a convenience for its users: it packages his code for
ASDF and keeps it running on today's Common Lisp implementations.

Deutsch's problem asks whether a function from one bit to one bit is constant
or balanced. A classical computer has to call the function twice to tell; a
quantum computer needs one call. The program below makes that one call, as an
oracle with its input on qubit 0 and its output on qubit 1, and then measures
qubit 0: 0 for a constant function and 1 for a balanced one. Each case pairs
a function, given by its truth table, with the answer the program should
give:

```lisp
(test-quantum-program
 '((qnot 1)
   (hadamard 0)
   (hadamard 1)
   (oracle oracle-tt 0 1)
   (hadamard 0))
 :num-qubits 2
 :cases '(((0 0) 0) ((1 1) 0) ((0 1) 1) ((1 0) 1))
 :final-measurement-qubits '(0)
 :threshold 0.01)
;; => (0 4.440892098500626d-16 4.440892098500626d-16 1 1)
```

The program gets every case right: no misses, an error no larger than
rounding, and one call to the oracle in every case. The
[usage guide](usage.md#reading-results) explains the five numbers.

| Page | Covers |
|---|---|
| [Usage Guide](usage.md) | Writing and running programs, the order of qubits, reading results, oracles, measurement and branching, precision, and gate compression |
| [Gate Reference](gate-reference.md) | Each of the 18 instructions a program can use, with its matrix and an example |
| [API Reference](api-reference.md) | The five exported names, then the unexported functions and variables that programs reach for |
| [Examples](examples.md) | Deutsch and Jozsa, teleportation, Lee Spector's own programs, and experiments to try |
| [Lee Spector's Notes](spector-notes.md) | QGAME's original documentation and version history, as Lee Spector wrote them |

## Installing

QGAME isn't in Quicklisp. Clone the
[repository](https://github.com/thephoeron/qgame) into
`~/quicklisp/local-projects/`, and then:

```lisp
(ql:quickload "qgame")
```

QGAME depends on nothing outside Common Lisp, so ASDF alone can load it as
well. This manual describes version 1.4.0. The file `gui.lisp` is Lee
Spector's graphical interface for Macintosh Common Lisp, kept for reference;
the system doesn't load it.

Conventions used on every page:

- Symbols are written without a package prefix when `qgame` exports them, and
  with `qgame::` when it doesn't. The unexported ones can change without
  notice. A program's instructions need no prefix, since QGAME reads them by
  name in any package.
- `;; =>` gives the values of the form above it, separated by commas;
  `;; prints:` gives a line that it prints; and `;; signals` gives the type
  of the condition that it signals. Blank lines and spacing in what a form
  prints aren't shown.
- Each page's examples run in order, in a fresh package of their own that
  uses `common-lisp` and `qgame`, and give what is shown on SBCL 2.7.0. The
  pages run one after another in one image. Floating-point results can differ in their last digits on other
  implementations. The script `test/tools/check-docs.lisp` runs them all.

## Authors

- Lee Spector, who wrote QGAME
- ["the Phoeron" Colin J.E. Lupton](https://github.com/thephoeron), who
  maintains this repository

This manual's text was written by Claude (Anthropic), orchestrated by
["the Phoeron" Colin J.E. Lupton](https://github.com/thephoeron). Lee
Spector's own notes are on [a page of their own](spector-notes.md), as he
wrote them.

---

QGAME is copyright &copy; 1999&ndash;2004 Lee Spector. The changes made in
this repository, and this manual, are copyright &copy; 2013&ndash;2026 the
[QGAME Authors](https://github.com/thephoeron/qgame#authors). The
repository's licence is in its
[`LICENSE`](https://github.com/thephoeron/qgame/blob/master/LICENSE) file.

Back to [//thephoeron.github.io/](https://thephoeron.github.io/)
