---
name: common-lisp-ecosystem
description: Use for Common Lisp, SBCL, Coalton, or ASDF code, and when running, debugging, profiling, or stopping a stuck SBCL.
metadata:
  version: "4.1.0"
---

## Running SBCL

Run isolated checks in a fresh process. In this example, `dir` names a scratch directory containing the check file. Use `--non-interactive` for ordered `--eval` and `--load` options; put forms needing ASDF in later options than `(require :asdf)`, because each option is read separately.

```sh
sbcl --non-interactive --eval '(require :asdf)' --load "$dir/probe.lisp"
```

Use `--script "$dir/probe.lisp"` when the file owns the whole run. Do not put `--eval` after `--script`: it is a script argument, not an option. Both modes disable the debugger, but script mode treats unhandled end-of-file or broken-pipe errors on standard input, output, or error specially; an exit status of zero alone does not prove the test ran. Require a nonzero test count and explicit result assertions.

Quicklisp must be loaded before the Lisp reader sees a `ql:` symbol. If it is installed and the project uses it, load its setup first, then read `(ql:quickload "project")` in a separate form or `--eval` option. Do not install it during a check without authorization.

## ASDF and package identity

Check the selected source with `asdf:system-source-file` before interpreting a load, test, or benchmark. A warm image may already have a system registered from another checkout. ASDF initializes its source registry on demand; configure it only if discovery needs it. A library bootstrap must not replace its caller's registry.

For an explicit definition file use `asdf:load-asd`, then `asdf:load-system`. A cached FASL may be outside the workspace even when the source is inside it. Resolve fixtures with `asdf:system-relative-pathname`, not `*load-truename*`, when running under ASDF.

```lisp
(asdf:load-asd #p"/absolute/path/to/project.asd")
(asdf:load-system "project")
(asdf:system-source-file "project")
(asdf:system-relative-pathname "project" "tests/fixture.dat")
```

These are examples: replace the pathname and system name with the actual project. Prefer specific registry directories over recursively scanning a parent containing unrelated build outputs. Run stub-package harnesses in a separate process: package definitions persist in the image.

When removing a module, check the `.asd` components and dependencies, package imports and exports, dependency pins, development environment, CI, callers, and tests together. `:export` interns a symbol but does not define a function, variable, or class. Check documented callable exports with `fboundp`; inspect the top-level outline and load the actual system too, because balanced forms can still be nested incorrectly.

For a test system in the primary definition file, give the secondary system the primary system name followed by `/`, as in `project/test`, and qualify `asdf:test-op` when the form may be read outside `ASDF-USER`. Verify that the test operation actually invokes the project's test runner and signals failure on failed assertions.

## Boundaries

Enforce construction invariants in `initialize-instance :after` or an applicable `shared-initialize` method when callers can directly instantiate an exported class. A convenience constructor alone does not cover that path.

```lisp
(defmethod initialize-instance :after ((object connection) &key)
  (unless (slot-boundp object 'endpoint)
    (error "endpoint is required")))
```

Pass untrusted text as an argument rather than a format control string, for example `(error "~A" message)`. Use explicit ASCII range checks for ASCII grammars: `digit-char-p` can accept non-ASCII digits. Apply the same predicate to detection, consumption, and conversion. Use the trust-boundaries skill for input limits and validation before lossy normalization.

## Concurrency and diagnosis

A timed `sb-thread:condition-wait` can return without reacquiring its mutex. Follow the SBCL manual's timeout handling: on a false return unwind without touching shared state protected by the mutex. Without a timeout, wait in a predicate loop and signal waiters when that predicate can change.

For deterministic profiling, instrument defined functions, exercise them, inspect the report, and remove the instrumentation. `sb-profile` is a package in SBCL; do not require it as a module. The following is an example; replace `profile-probe` with a function defined in the target image.

```lisp
(sb-profile:profile profile-probe)
(profile-probe 2)
(sb-profile:report)
(sb-profile:unprofile)
```

## Coalton

Within `coalton-toplevel`, give a function signature with `declare` and its implementation with `define`. A `lisp` bridge trusts its declared result type; check that the Common Lisp body returns that type.

```lisp
(coalton-toplevel
  (declare random-int (Integer -> Integer))
  (define (random-int n)
    (lisp Integer (n)
      (cl:random n))))
```

For ASDF system changes or concurrent builds, splitting Lisp files, read-time evaluation, reload safety, mutable keys, or file publication, read [ASDF and source reliability](references/asdf-and-source-reliability.md). For hang diagnosis, process cleanup, callbacks, or statistical profiling, read [SBCL operations](references/sbcl-operations.md).

Use the paredit-cli skill for structural Lisp editing.
