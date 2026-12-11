## Source and build isolation

When concurrent ASDF runs can write the same FASL, give each invocation its own output-translation root before loading; do not delete a shared cache. Confirm the source and translated outputs selected by each process.

Keep each source fragment independently readable as complete top-level forms. A line-based split can cut a form and turn a load-order investigation into a reader error.

## Read and reload boundaries

A `#.` form is evaluated by the reader. Make its dependencies available before that form is read, including ASDF component dependencies, and prefer a normal symbol reference when a read-time value is unnecessary.

Do not redefine a `defconstant` with a value that is not `eql` to the old value. Reloading compound constants can produce a fresh object; use `defvar` or `defparameter` when rebinding is appropriate, or a project-provided constant facility whose equality contract covers reloads.

## Mutable data

An `equal` hash table can depend on the contents of a string key. Copy a caller-owned string before storing it if the caller may mutate it; the effect of changing a key in a way visible to the hash test is unspecified.

When cached data depend on mutable objects, ensure every mutation that can change the result invalidates the cache. A revision counter is insufficient if callers can mutate owned objects without advancing it. Test consumers immediately after both additions and removals.

## Publishing

For file publication use the code-design skill. Before publication, a failed attempt must preserve the existing target and clean up only its own temporary file. For an `open` with `:if-exists nil`, retry a bounded number of times only when it returns `nil`; propagate other errors.

