---
name: nix-ecosystem
description: Use when writing Nix expressions, flakes, Home Manager or nix-darwin modules, or nixpkgs packages, and when judging Nix checks.
metadata:
  version: "3.1.0"
---

## Flake inputs and checks

Confirm the source type before evaluating a local flake. Inside a Git checkout a path-like reference normally uses the Git index and excludes untracked files. Use `git ls-files --error-unmatch <path>` to check a new file, or use an explicit `path:` reference when the filesystem tree is intended. Inspect that tree for unrelated files first; a non-colocated jj workspace may not be a Git checkout.

Inspect available checks and systems with `nix flake show --all-systems <flake>`; evaluate a particular attribute with `nix eval <flake>#<attribute>`. A passing `nix flake check <flake>` covers its documented output checks, not arbitrary module options or activation. A Darwin system needs its own target build or evaluation; `--all-systems` includes other systems but building them still needs a compatible builder or substitute. Check that selected checks consume the changed files.

Use `follows` only when the consumer and upstream are compatible with the shared input. Multiple lock nodes alone do not establish a defect: a flake consumed as an overlay or module may not use its own nixpkgs input. When pinning releases, inspect the actual tags and upstream compatibility rather than assuming a forge's latest published release is its newest tag.

## Modules and packaging

Trace a module through its importer before choosing an option: NixOS, nix-darwin and Home Manager have distinct option sets even when paths have the same name. Imports need arguments available during import resolution; use `specialArgs` with `nixosSystem` and `extraSpecialArgs` with standalone `homeManagerConfiguration`, not a value that depends on the final module configuration. A Home Manager file sourced from the store is read-only, so check whether the application expects to rewrite it. Verify freeform settings against the application's schema.

Before changing a builder or hash, read the documentation or source at the project's pinned nixpkgs revision. For Rust, inspect `cargoDeps` as well as `cargoHash` when overriding a version: updating an outer attribute need not reconstruct already-computed vendored dependencies. `fetchCargoVendor` requires the correct source and dependency hash. For pnpm, align the pnpm version used by `fetchPnpmDeps` and `pnpmConfigHook` with the lockfile and pinned nixpkgs version; specify `fetcherVersion` and regenerate the hash when it changes. Derive local package versions from an authoritative manifest when it is already available; a remotely fetched source cannot supply the version needed to select that same source.

When a Darwin package needs a specific SDK version, use the corresponding `apple-sdk_NN` in `buildInputs`; check the pinned nixpkgs for available versions.

Reading a derivation output during evaluation can trigger import-from-derivation and require a builder for that output's platform. Prefer source data for shared modules; diagnose with `nix eval --option allow-import-from-derivation false <flake>#<attribute>`. Declare sandbox build tools as inputs and resolve executables through those inputs rather than assuming host paths or network access.

When resolving an executable that may be a multicall symlink, preserve the selected path and basename for execution. Canonicalize only for comparison: a multicall binary may dispatch on the name used to invoke it, so executing its resolved target can select a different program.

## Secrets and activation

Keep plaintext secrets and private keys out of source paths and generated store files: store contents can be readable by local users and distributed in closures. List an output closure with `nix-store -q --requisites <outPath>`, then inspect generated content and inputs within the authorized scope; filenames alone cannot prove secret bytes are absent. Use runtime paths for secret material.

Apply the code-design skill, "Idempotent operations". For Home Manager, put side effects after `writeBoundary` and honor `DRY_RUN` using its `run` helper.

Treat privileged activation writes under user-controlled directories as a trust boundary. A path check followed by a path-based write can race with a symlink replacement. Apply the trust-boundaries skill, "Time-of-check to time-of-use", and retain descriptor-relative access through the operation. From root activation, do not use path-based `mkdir -p`, `chmod`, `chown`, or `install` on user-writable paths. A subprocess given the original path resolves it again and reintroduces the race even after descriptor validation. On macOS, `/var`, `/tmp`, and `/etc` are aliases into `/private`, so blanket `O_NOFOLLOW` rejects valid paths; canonicalize only these fixed aliases from an allowlist and traverse everything else strictly.

## Cross-platform and deployment

Inspect the requested platform and configured builder before diagnosing a Linux derivation on Darwin. A cache miss needs a compatible builder; do not declare Linux build capability merely to request a substitute. Check `preferLocalBuild` and `allowSubstitutes` separately on the derivation.

For Home Manager launchd jobs, inspect the job's `config.EnvironmentVariables` when it needs a variable: login shell initialization is not evidence that the job received it. Use the correct Home Manager or nix-darwin option namespace. When a long-lived process needs a GC root, preserve the registered root path: create a replacement symlink under a temporary name and rename it over the existing one without removing the old root first.

When using a PID file, save and compare a composite process identity including canonical executable path and start time immediately before each signal; PID reuse can still race with a path-based signal, so use a stable process handle where available.

Before retrying an interrupted deployment, inspect the target's actual activation state and running process. A lock file's presence alone does not establish that a lock is held; removing it can create a second lock domain. Follow the pinned deployment tool's documentation and preserve its rollback behavior.
