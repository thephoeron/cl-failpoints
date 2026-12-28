# Changelog

All notable changes to cl-failpoints. Versions follow [Semantic Versioning 2.0.0](https://semver.org/).

## 0.0.2 (2026-12-28)

A maintenance review. The API is unchanged: the same 54 exported symbols, with the same behaviour apart from the fix below.

### Fixed

- `parse-failpoint-spec`, and so `configure-failpoints` and `configure-failpoints-from-environment`, signalled the Lisp reader's own error, not `invalid-failpoint-spec` as documented, for a number token that fits the grammar but that the reader can't turn into a number: a ratio with a zero denominator, such as `1/0`, or a float outside the implementation's range, such as `1e400` on SBCL. It now signals `invalid-failpoint-spec` at the token, in a value and in a modifier alike.

### Added

- Docstrings for the exported accessors of `sweep-run`, `sweep-report` and `coverage-report`, the readers of the three condition types, and the internal helpers that had none.
- `:homepage`, `:bug-tracker` and `:source-control` in the system definition.
- CI on GitHub Actions: SBCL, CCL, ECL, ABCL and Clasp on Linux. CLISP and CMUCL are left out because bordeaux-threads doesn't load on them (issues 2 and 3).
- `tests/tools/coverage.lisp` (branch coverage with sb-cover) and `tests/tools/deliberate-breaks.lisp` (63 deliberate breaks, each of which the tests catch).

### Changed

- The tests use cl-falsify instead of Parachute: 78 tests in place of 64, every old check kept, with seeded trials over drawn inputs, a statistical test of `:probability`, hostile input for the configuration parser, and a test of the exported API. The environment-variable test now runs wherever UIOP can set a variable, not on SBCL only.
- The README's environment section no longer says the parser doesn't use the Lisp reader: it hands the reader number tokens it has already checked, with `*read-eval*` off.

## 0.0.1 (2026-11-28, not tagged)

The first version.
