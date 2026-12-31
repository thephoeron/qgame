# Changelog

QGAME follows [Semantic Versioning](https://semver.org/spec/v2.0.0.html). This
log starts with 1.3.1; the history of Lee Spector's own versions is in
[docs/index.md](docs/index.md).

## 1.3.1

### Fixed

- QGAME loads without the GSL C library and without Tk. It declared GSLL,
  cl-ppcre, cl-fad and LTK, but none of its loaded code uses them, so they are
  gone from `qgame.asd`. A load failure in Antik, which GSLL pulls in, was
  reported in issue 1.
- A compressed program runs. A `MATRIX-GATE` form read `*ALL-QUBITS*`, which
  nothing set; it now acts on all the qubits of the system that runs it when
  that variable is unbound, and on `*ALL-QUBITS*` when a program binds it.
- `NAND` and `CPHASE-OLD` can be compressed, and `PRINTAMPS` and `INSP` stay
  in place in a compressed program instead of stopping the compression.
- `MAX-DEPTH` accepts a form that holds `NIL`, such as a `MATRIX-GATE` form
  with an empty history.
- Compressing a form that QGAME doesn't know signals an error that names the
  form.

### Changed

- `EVAL-WHEN` uses the standard situation `:COMPILE-TOPLEVEL` in place of
  the deprecated `COMPILE`.
- The documentation describes the `MATRIX-GATE` form, gate compression, the
  order of qubits and the package of a program's instructions.
- The README says how to load and test QGAME, which implementations CI tests,
  and that QGAME isn't in Quicklisp; the Quicklisp badge is gone.

### Added

- Docstrings for `QUANTUM-SYSTEM`, each of its slots, and every variable and
  function that had none.
- A test suite of 52 cl-falsify tests (`qgame/test`), with a coverage script
  and a list of deliberate faults that the tests have to catch.
- GitHub Actions CI on SBCL, Clozure CL, ECL, ABCL, Clasp, CLISP and CMUCL.
