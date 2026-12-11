## Distinguish interactive and batch failures

Keep the debugger available when investigating a failure interactively. In automation, use the noninteractive options in the main skill; add `--no-sysinit --no-userinit` when the run must exclude initialization files.

## Diagnose hangs

First locate the phase: compare ASDF setup, system discovery, compilation, and loading in fresh processes. For ASDF discovery, compare requiring ASDF with loading ASDF's own system and finding the project system before bisecting its source. When compilation is the suspected phase, isolate complete top-level forms and inspect macroexpansion size. Rerun the original combined failure after isolated probes.

A timeout or unchanged CPU time does not by itself prove a deadlock. Inspect the process started by the current run, its state, and available stack or diagnostics; preserve the output. Before signaling a process group, verify that it belongs to this run. Use a parent-side timeout with a kill grace when a child must be bounded, and check that the timeout utility and its process-group semantics match the environment.

## Threads and profiling

Do not invoke a callback under a state mutex when that callback can reenter code that needs the same mutex. Update state under the lock, release it, and then invoke the callback; record callback failure afterward if the contract requires it.

For statistical profiling, load the `sb-sprof` module before reading forms that use its package. For deterministic profiling use the main skill's `sb-profile` example. Consult the performance-benchmarking skill before interpreting either result.
