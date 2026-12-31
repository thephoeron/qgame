# QGAME

[![DOI](https://zenodo.org/badge/15455903.svg)](https://zenodo.org/badge/latestdoi/15455903)
[![MIT License](https://img.shields.io/badge/license-MIT-blue.svg)](./LICENSE)

Lee Spector's QGAME: Quantum Gate and Measurement Emulator, a quantum computer simulator

> **QGAME is Lee Spector's work.** It accompanies his book _Automatic Quantum Computer Programming: A Genetic Programming Approach_ (Kluwer Academic Publishers, 2004), which includes its source code as an appendix, and he distributed it from his [QGAME page](http://faculty.hampshire.edu/lspector/qgame.html). This repository is kept as a convenience for its users: it packages his code for ASDF and keeps it running on current Common Lisp implementations.

Unofficial Fork from http://faculty.hampshire.edu/lspector/qgame.html

Updated for ASDF and portable Common Lisp, and tested on eight implementations.

## Introduction

*From the original documentation*:

QGAME (Quantum Gate And Measurement Emulator) is a system, that allows a user to run quantum computing algorithms on an ordinary digital computer. Because quantum computers have complexity advantages over classical computers, any classical emulator will necessarily be less efficient than the quantum computer that it is emulating. QGAME nonetheless allows the user to find out what outputs the quantum program would produce, and with what probabilities (since quantum computation is in general not deterministic).

QGAME is based on the "quantum gate array" model of quantum computation, in which quantum "gates" (represented as square matrices) are applied to a register of qubits (via tensor product formation and matrix multiplication). QGAME always starts with all qubits having the value zero (in the state `|00...0>`), applies a sequence of gates, and returns values about the resulting state. Measurement gates cause the system to branch, following one execution path (with the appropriate quantum state collapse) for each possible value. Final measurements are made across the end-states of all of the resulting branches.

## User Manual

The [QGAME User Manual](https://thephoeron.github.io/qgame/) has a usage guide, a reference entry for each of the 18 instructions a program can use, an API reference, worked examples, and Lee Spector's original notes, word for word. Its sources are in [`docs/`](docs/index.md), and every example in it is checked against QGAME.

## Usage

QGAME isn't in Quicklisp. Clone this project into `~/quicklisp/local-projects/`, then:

```lisp
(ql:quickload "qgame")
```

QGAME depends on nothing outside Common Lisp. The file `gui.lisp` is Lee Spector's original graphical interface for Macintosh Common Lisp, kept for reference; the system doesn't load it.

A program can be written in any package: its instructions match QGAME's by name, unless a symbol has a function of its own, which it then calls.

```lisp
(qgame:execute-quantum-program '((hadamard 0) (cnot 0 1)) 2)
```

A gate that names one qubit twice signals an error and changes nothing.

## Tests

The tests use [cl-falsify](https://github.com/thephoeron/cl-falsify), from Quicklisp:

```lisp
(ql:quickload "qgame/test")
(asdf:test-system "qgame")
```

They check each gate against its published matrix, the order of the qubits, oracles, measurement and branching against the Born rule, the algorithms of Deutsch and Jozsa, Grover and teleportation, Lee Spector's own examples, programs written in another package, and gate compression. On SBCL they reach every branch of QGAME's code. `test/tools/coverage.lisp` writes the coverage report, `test/tools/deliberate-breaks.lisp` checks that the tests catch each of a list of deliberate faults, and `test/tools/check-docs.lisp` runs the examples in the manual and checks what they give.

GitHub Actions runs them on Linux for every push and pull request that changes Lisp source, a system definition, the manual or the CI, each Lisp from its most recent binary release, and checks the manual's examples on SBCL:

| Implementation | Version | Result |
|---|---|---|
| SBCL | 2.7.0 | passes (61 tests) |
| Clozure CL | 1.14 | passes (60 tests) |
| ECL | 21.2.1 (Ubuntu 24.04) | passes (60 tests) |
| ABCL | 1.9.2 | passes (60 tests) |
| Clasp | nightly 3.0.1-432 (Ubuntu 24.04) | passes (60 tests) |
| CLISP | 2.49.93+ (Ubuntu 24.04) | passes (60 tests) |
| CMUCL | 21f | passes (60 tests) |
| LispWorks | 8.1.2, on Windows | passes (60 tests) |

One test, of the documentation of each slot, runs on SBCL only. Only SBCL decides whether a run passes; each implementation shows its own result. Continuous integration doesn't cover LispWorks, whose tests were run by hand on 2026-12-31. On CLISP, a program whose angles are single floats is computed in single floats, since CLISP's float contagion goes to the less precise format by default.

## License

Copyright &copy; 1999&ndash;2026, the Authors and contributors. Released under the MIT License. See `qgame/LICENSE` for more information.

## Authors

- Lee Spector, the original author of QGAME
- ["the Phoeron" Colin J.E. Lupton](https://github.com/thephoeron), maintainer of this fork

The test suite, the CI, the user manual and the 2026 maintenance were written by Claude (Anthropic), directed by Colin J.E. Lupton.
