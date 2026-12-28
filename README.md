# cl-failpoints

Named fault-injection points and systematic failure sweeps for Common Lisp.

Error-handling code is the least-tested code in most programs, because the failures that drive it (a full disk, a socket reset mid-read, a malformed reply) are hard to produce on demand. `cl-failpoints` lets you mark the places in your own code where things can fail. Tests, a CI job or an operator can then make those places fail on purpose, by name, without mocking anything.

It fills the role that the `fail` crate plays for Rust, `gofail` and `failpoint` play for Go, and `libfiu` plays for C. It adds two things those don't have: **failure sweeps**, which fail every recorded hit in turn and check an invariant after each run, and an **error-path coverage** report.

## Quick start

```lisp
(ql:quickload "cl-failpoints")

;; 1. Mark a place that can fail. The body is the normal code.
(defun write-block (store key bytes)
  (failpoints:failpoint (store/write-block key)
    "Writing one block to the store."
    (%really-write store key bytes)))

;; 2. In a test, make it fail.
(define-condition disk-full (error)
  ((path :initarg :path :initform nil :reader disk-full-path)))

(failpoints:with-failpoints ((store/write-block '(:error disk-full) :after 2 :times 1))
  (run-import))          ; the third write signals DISK-FULL

;; 3. Or fail every hit in turn, checking an invariant after each run.
(failpoints:print-sweep-report
 (failpoints:sweep-failpoints (lambda () (run-import))
                              :reset (lambda () (reset-store))
                              :check (lambda () (assert (store-consistent-p)))))
```

When no failpoint is enabled, a `failpoint` form runs its body after testing two special variables. Release builds can remove failpoints entirely (see [Release builds](#release-builds)).

## Failpoint sites

```lisp
(failpoint name &body body)
(failpoint (name &rest context-args) &body body)
```

- **Name:** a non-NIL symbol, not evaluated. Every `failpoint` form with the same name shares one site, so they share one configuration and one set of counters.
- **Context arguments:** evaluated only when some failpoint is armed, and passed to `:when` predicates and `:call` functions. Because they're evaluated only some of the time, they shouldn't have side effects.
- **Documentation:** as with `defun`, a leading string in a body of more than one form is a docstring.
- **Registration:** sites register themselves at load time. `list-failpoints` and `find-failpoint` describe them, giving the name, files, documentation, hit and trigger counts, and the action currently in effect. `reset-failpoint-counts` zeroes the counts.

## Actions and modifiers

`enable-failpoint` configures a failpoint globally, for every thread. `disable-failpoint` and `disable-all-failpoints` remove global configurations.

```lisp
(failpoints:enable-failpoint 'store/write-block '(:sleep 0.2) :probability 1/10)
```

| Action | Effect |
|---|---|
| `(:error datum &rest args)` | Call `error` with the arguments |
| `(:signal datum &rest args)` | Call `signal`; if it returns, run the body |
| `(:warn datum &rest args)` | Call `warn`, then run the body |
| `(:return &rest values)` | Skip the body and return the values |
| `(:sleep seconds)` | Sleep, then run the body |
| `(:call function)` | Skip the body and return what the function returns when applied to the context arguments |
| `(:invoke-restart restart &rest args)` | Invoke a restart visible at the site |
| `:break` | Call `break`, then run the body on continue |
| `:off` | Run the body; counts hits but is not a trigger |

The modifiers are applied in this order on each hit:

| Modifier | Effect |
|---|---|
| `:when predicate` | Called with the context arguments; hits where it returns false are ignored |
| `:after n` | Skip the first N hits that passed `:when` |
| `:times n` | Fire at most N times, then behave as `:off` |
| `:probability p` | Fire with probability P, a real between 0 and 1 |

Probabilities come from a built-in SplitMix64 generator rather than `random`, because standard Common Lisp can't seed a `random-state` from an integer. Call `(seed-failpoints n)` to replay a run; the default seed is `*failpoint-seed*`. The same seed gives the same sequence on every implementation.

Enabling an existing name replaces its configuration and resets its counters. A malformed action or modifier signals `invalid-failpoint-action`. A name doesn't need a site yet: a site loaded later picks up its configuration.

## Scoped configuration

```lisp
(failpoints:with-failpoints ((store/write-block '(:error disk-full) :times 1)
                             (net/read '(:sleep 2)))
  (run-import))
```

Each binding is `(name action-form &rest modifier-forms)`. The name isn't evaluated, but the action and modifier forms are, so a literal action needs quoting. Every binding is validated before the body runs. `call-with-failpoints` is the functional form: it takes specs as data and a thunk.

Scoped settings:

- apply only to the current thread;
- shadow global settings and outer scopes (`:off` in a scope switches off a global setting there);
- aren't seen by threads started inside the scope;
- end when the body returns or exits non-locally.

Global configuration and all counters are protected by a lock, so `:after` and `:times` stay exact when many threads hit the same failpoint. `:when` predicates and actions never run while the lock is held.

## Environment configuration

```sh
CL_FAILPOINTS='store/write-block=2>50%1*error(disk-full, :path, "/tmp"); net/read=sleep(2)' sbcl ...
```

```lisp
(failpoints:configure-failpoints-from-environment)   ; reads CL_FAILPOINTS
```

The grammar (whitespace is allowed around tokens):

```
spec      := entry { ";" entry }          ; empty entries are ignored
entry     := name "=" term
term      := { modifier } action [ "(" [ value { "," value } ] ")" ]
modifier  := integer ">"                  ; :after         skip N hits first
           | number "%"                   ; :probability   N percent
           | integer "*"                  ; :times         fire at most N times
action    := off | break | error | signal | warn | return | sleep
           | call | invoke-restart        ; case-insensitive
value     := number | "string" | symbol
```

Each modifier may appear at most once, in any order.

The parser reads the string itself, and hands the Lisp reader only number tokens it has already checked, with `*read-eval*` off, so the string can't run code:

- **Nothing is evaluated,** and no symbol is created except keywords.
- **Symbols must already exist.** They're written `pkg:name`, `pkg::name`, `:keyword`, or as a bare name looked up in the `:package` argument (default `*package*`). Names are upcased.
- **Bare failpoint names** are first matched against the loaded failpoints, so `store/write-block=off` works from any package. If two loaded failpoints share the name, you're asked to add the package prefix.
- **Numbers** are read as Lisp reads them, floats as double floats. A number this Lisp can't represent, such as `1/0` or a float outside its range, is an error in the spec like any other.
- **`call(...)`** only accepts the symbol of an existing function. Anyone who can set the variable can make a failpoint call any existing function, so treat `CL_FAILPOINTS` as trusted input, like the rest of the process's environment.

`parse-failpoint-spec` turns a string into specs for `call-with-failpoints`. `configure-failpoints` enables a string's specs globally: it validates the whole string first, so it enables everything or nothing. Errors signal `invalid-failpoint-spec`, which shows the position:

```
Invalid failpoint spec at position 13: unknown action "explode"; expected one of off, break, error, signal, warn, return, sleep, call, invoke-restart
  test/plain=2>explode(1)
               ^
```

## Failure sweeps

`sweep-failpoints` generalises SQLite's "fail the Nth allocation" loop to named sites and the condition system:

1. Call `:reset`, then run the thunk once while recording every failpoint hit, in order. This is the baseline.
2. For each recorded hit N: call `:reset`, run the thunk again with **only its Nth hit failing**, and let the failure propagate or be handled by the code under test.
3. Call `:check` after every run. A check fails only if it signals a condition, so `(assert ...)` works.

Here's a sweep of a store whose batch import should be all-or-nothing, but whose commit applies items one at a time:

```
Sweep: 6 injection runs over 6 hits at 2 sites; 2 check failures.
Baseline: handled, check passed.
   #  Site                           Outcome     Check   Restarts at site
   1  FIXTURE/STAGE                  escaped     passed  SKIP-ITEM
   2  FIXTURE/STAGE                  escaped     passed  SKIP-ITEM
   3  FIXTURE/STAGE                  escaped     passed  SKIP-ITEM
   4  FIXTURE/APPLY                  escaped     passed  
   5  FIXTURE/APPLY                  escaped     failed  
        check: The assertion (STORE-CONSISTENT-P *STORE*) failed …
   6  FIXTURE/APPLY                  escaped     failed  
        check: The assertion (STORE-CONSISTENT-P *STORE*) failed …
```

Options:

- **`:inject`** says what a failing hit does. The default signals `injected-failure`, which records the site name and hit number. It can also be an action, such as `'(:return nil)` to skip the body silently, or a function of the site name and the list of context arguments, whose values the failpoint returns.
- **`:only`** is a list of failpoint names: only their hits are counted and failed.
- **`:max-runs`** caps the number of injection runs.

The result is a `sweep-report`. `sweep-report-failures` gives the runs whose check failed (the baseline first, if it failed), and `print-sweep-report` prints the table above. Each `sweep-run` records:

- the hit number and site, and the context arguments the baseline saw there;
- whether the target hit was reached;
- the outcome, `:handled` (the thunk returned) or `:escaped`, and any escaping condition;
- the check result and any condition it signalled;
- the restarts the code under test had set up at the site;
- any sites the baseline never reached.

A failure can send the code down a different path. When that happens, a run's target hit may never come, and the run reports it as not reached. A run may also reach sites the baseline never hit; those are listed in its `new-sites`.

`record-failpoint-hits` records a thunk's hits, with their context arguments and visible restarts, without failing any.

## Error-path coverage

```lisp
(multiple-value-bind (report values)
    (failpoints:with-failpoint-coverage (:packages '(#:my-lib))
      (run-my-test-suite))
  (failpoints:print-coverage-report report))
```

```
Failpoint coverage: 7 sites, 3 reached (43%), 1 triggered (14%).
  FIXTURE/APPLY                            hits      9  triggers      3
  FIXTURE/STAGE                            hits     12  triggers      0
  ...
Never reached: TEST/RECOVERY TEST/STRING-BODY TEST/TWO-VALUES TEST/WRITE-BLOCK
Reached but never failed: FIXTURE/STAGE TEST/PLAIN
```

`with-failpoint-coverage` resets the counts and counts every hit while its body runs, even when nothing is enabled. A site is **reached** if it was hit, and **triggered** if an action other than `:off` fired there. "Reached but never failed" lists the error paths whose failure handling no test exercised.

- `failpoint-coverage` builds a report from the current counts without resetting them.
- The `coverage-reached`, `coverage-unreached`, `coverage-triggered` and `coverage-untriggered` functions return lists of names.
- `:packages` limits a report to the failpoints in the given packages.
- The counts are shared by all threads. A measurement therefore covers every thread, but two measurements running at once share counts. A nested measurement shares its outer one's counts instead of resetting them.

## Release builds

Push `:cl-failpoints-disable` onto `*features*` before compiling your code:

```lisp
(push :cl-failpoints-disable *features*)
(asdf:load-system "my-app" :force t)
```

Every `failpoint` form then expands to `(progn ,@body)`. The site isn't registered and its context arguments aren't evaluated, so the code carries no failpoint cost at all. The feature is checked when each `failpoint` form is macroexpanded, so code compiled before you set it keeps its failpoints until it's recompiled.

## Library authors

If your library wraps I/O, a network protocol, a database or foreign calls, put a `failpoint` around each operation that can fail and document the names. Your users can then test their own error handling against your real failure modes, with no access to your internals.

## Portability

The library uses standard Common Lisp plus `bordeaux-threads` for its lock and `uiop` for environment variables. It has no implementation-specific code, but it needs a Lisp that bordeaux-threads supports.

GitHub Actions runs the tests on Linux on every push and pull request that changes Lisp code, each Lisp from its most recent binary release (Clasp from its developers' nightly package, since it has no release binary). Only SBCL has to pass for a run to pass; each Lisp shows its own result. These are the results for 0.0.2:

| Implementation | Version | Result |
|---|---|---|
| SBCL | 2.6.11 | 78 of 78 tests pass |
| Clozure CL | 1.14 | 77 pass, 1 skipped (`:break`) |
| ECL | 21.2.1 | 77 pass, 1 skipped (`:break`) |
| ABCL | 1.9.2 | 76 pass, 2 skipped (`:break`, setting an environment variable) |
| Clasp | nightly, 3.0.1-432 | 77 pass, 1 skipped (`:break`) |
| CLISP | 2.49.93+ (Ubuntu 24.04) | Not tested: Ubuntu's CLISP has no threads, which bordeaux-threads requires ([issue 2](https://github.com/thephoeron/cl-failpoints/issues/2)) |
| CMUCL | 21f | Not tested: bordeaux-threads has no compare-and-swap for it, so it doesn't compile ([issue 3](https://github.com/thephoeron/cl-failpoints/issues/3)) |
| LispWorks | 8.1.2 (Windows) | Not in CI; run by hand, see [Running the tests](#running-the-tests) |

Two tests can't run everywhere, and are skipped where they can't:

- The `:break` test needs SBCL: `break` binds `*debugger-hook*` to NIL, so only SBCL's `sb-ext:*invoke-debugger-hook*` can catch it.
- The environment-variable test sets the variable with UIOP, which can't set one on ABCL.

The standard lets an implementation drop docstrings. ECL 21.2.1 drops those set on structure accessors, such as `sweep-run-outcome`; the test of docstrings allows for that ([issue 4](https://github.com/thephoeron/cl-failpoints/issues/4)).

## Known limits

- **Threads:** recording and sweeps observe only the current thread. `with-failpoints` doesn't carry over into threads started inside it. Coverage counts are global.
- **Concurrency:** concurrent coverage measurements share counters, and `reset-failpoint-counts` affects everyone.
- **Hit counts:** hits are counted only while failpoints are armed, meaning some failpoint is enabled, a scope or sweep is active, or a coverage measurement is running.
- **Names:** the environment-variable parser upcases names, so it can't refer to symbols with lowercase names.
- **Divergence:** a sweep reports divergence but doesn't explore the new paths it finds.

## Running the tests

```lisp
(asdf:test-system "cl-failpoints")
```

The tests use [cl-falsify](https://github.com/thephoeron/cl-falsify), which is in Quicklisp from its 2026-12-26 dist. Each of the 78 tests states a claim that a run could show to be false. Tests over drawn inputs run 150 trials (300 for the hostile-input test), enough to bound the failure rate below 1/50 (1/100) at 95% confidence; a test of `:probability` checks the rate it gives against a 99.99% Wilson interval. cl-falsify prints the seed of each run and of each failing trial, and replays a failure from its seed before giving a verdict. A pass corroborates a claim; it never proves it. The tests read the same with LF or CR LF line endings.

Two tools in `tests/tools/` are run by hand on SBCL, from the repository root:

- `sbcl --non-interactive --no-userinit --load tests/tools/coverage.lisp` measures branch coverage with sb-cover and writes a report to `coverage/`. For 0.0.2, 189 of 190 branches are reached; the one left can't be reached (a `realp` test on a number that always reads as a real).
- `sbcl --non-interactive --no-userinit --load tests/tools/deliberate-breaks.lisp` breaks the library on purpose in 63 ways, each in a fresh SBCL, and checks that every test aimed at a break fails. For 0.0.2, all 63 are caught, and every test is aimed at by at least one.

On LispWorks, with Quicklisp installed, from the repository root:

```lisp
(load "~/quicklisp/setup.lisp")
(push (truename ".") asdf:*central-registry*)
(ql:quickload "cl-failpoints/tests")
(asdf:test-system "cl-failpoints")
```

## About this library

`cl-failpoints` is part of the **Random Lisp Libraries** project: novel, portable Common Lisp libraries that fill gaps in the tools available to Lisp programmers.

- **Author:** Claude (Opus 5.5, an AI model made by Anthropic) designed, wrote and tested it, starting from a scheduled task on 2026-11-28. That task asked for a fresh idea for a portable library that no existing Lisp library covers, pitched with an implementation plan.
- **Maintainer:** "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com> orchestrated the work, approving the pitch, the plan and each step, and maintains the library.
- **0.0.2:** Claude reviewed the code, fixed the fault listed in the [changelog](CHANGELOG.md), added docstrings, moved the tests to cl-falsify and wrote the CI, the coverage and deliberate-breaks tools, and the README's sections on portability and tests, in a maintenance review orchestrated by Colin.

A survey of Quicklisp, Ultralisp and GitHub's code index found no existing Common Lisp failpoint library. It did find projects that build one-off fault injection for their own tests.

## License

MIT. See [LICENSE](LICENSE).
