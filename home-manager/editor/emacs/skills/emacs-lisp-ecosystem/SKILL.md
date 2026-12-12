---
name: emacs-lisp-ecosystem
description: Use when editing or checking Emacs Lisp in this repository's Emacs config (init.org, early-init.org), adding an Emacs package to it, or probing the running Emacs daemon.
metadata:
  version: "1.0.0"
---

## Configuration and packages

Use the locked org-babel Nix input from `home-manager/editor/emacs/default.nix` to tangle `home-manager/editor/emacs/elisp/init.org` and `home-manager/editor/emacs/elisp/early-init.org`. Do not substitute Org Babel's own tangler: this implementation selects `emacs-lisp` blocks when `:tangle` is absent or `yes`, copies their lines in file order, ignores other header arguments, and does not expand noweb. Use `:tangle no` to exclude a block. Keep a unique `CUSTOM_ID` on new headings.

Select packages in `home-manager/editor/packages/epkgs/packages/`; `emacsWithPackagesFromUsePackage` receives an empty config. `init.org` uses `autoload-if-found` and `with-eval-after-load`, not `use-package` or `leaf`; put package build fixes in an `override` in `home-manager/editor/packages/default.nix`. `autoload-if-found` in init.org does nothing when `locate-library` cannot find the library. Confirm a new package exists in the pinned package set and is selected. Do not use that helper to make a macro available for byte compilation.

## Check a change

Generate a scratch tangle from the repository root with the same locked input. Set `dir` to an existing scratch directory, `name` to `init` or `early-init` for each changed file, and `source_file` to the absolute path of the corresponding Org file. `$dir/$name.el` must not exist. Use the same name for its baseline and compilation.

```bash
set -o pipefail
ORG_SOURCE="$source_file" nix eval --raw --impure --expr '(builtins.getFlake (toString ./.)).inputs.org-babel.lib.tangleOrgBabel { languages = [ "emacs-lisp" ]; } (builtins.readFile (builtins.getEnv "ORG_SOURCE"))' | aitools --root "$dir" write "$dir/$name.el" --stdin >/dev/null
```

Ensure the first tangled line contains the lexical-binding cookie. Check the tangle's structure with the paredit-cli skill: init.org is Org, so edit its blocks as Org text. A balanced tangle alone does not establish correct nesting or runtime behavior.

Byte-compile only the scratch tangle, never the installed init file; an adjacent compiled file can shadow later source updates. With `dir` as above, run:

```sh
(cd "$dir" && emacs -Q --batch -f batch-byte-compile "$name.el") > "$dir/compile.log" 2>&1
```

For a baseline, set `base_rev` to the comparison revision and `base_dir` to another existing scratch directory by absolute path. Extract the matching Org file, set `source_file` to `$base_dir/$name.org` and `dir` to `$base_dir`, then repeat the tangle and compile with the same environment.

```bash
set -o pipefail
jj file show --ignore-working-copy -r "$base_rev" "home-manager/editor/emacs/elisp/$name.org" | aitools --root "$base_dir" write "$base_dir/$name.org" --stdin
```

Compare diagnostics after removing line numbers: a successful compile can still produce warnings, and the baseline already has warnings. In Emacs 31.2, setting `byte-compile-warnings` to `'(cl-functions)` suppresses most warnings in this init but leaves malformed-function warnings; use `-Q` for the baseline.

## Running daemon

Treat the daemon as the user's editor. Probe it with read-only expressions; use a separate process for changed code or instrumentation. For a liveness check:

```sh
emacsclient --eval '(emacs-pid)'
```

An error in `after-init-hook` terminates the daemon and launchd repeatedly restarts it; an error in `emacs-startup-hook` does not terminate it. When adding a hook, create a fresh absolute scratch directory `$dir` with a `$dir/home` subdirectory and a minimal `$dir/init.el` containing only the hook function and its registration; do not load the full tangle. Set `$name` to a unique daemon name and start it with `HOME="$dir/home" TMPDIR="$dir" emacs --fg-daemon="$name" --init-directory="$dir"`. Connect with `emacsclient -s "$socket" --eval '(emacs-pid)'`, setting `$socket` to the scratch daemon socket, such as `$dir/emacs$(id -u)/$name`, instead of relying on `EMACS_SOCKET_NAME`.

On Darwin the configured activation can restart the daemon, and early-init disables auto-save. Treat activation as a restart and obtain approval before switching. For tty failures, inspect the daemon's environment: the configured launchd service supplies `TERMINFO_DIRS`.
