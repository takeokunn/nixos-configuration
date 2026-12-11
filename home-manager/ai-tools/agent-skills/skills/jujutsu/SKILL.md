---
name: jujutsu
description: "Use for jj version control, including shared workspaces, history edits, conflicts, recovery, and pushing."
metadata:
  version: "1.5.0"
---

## Workspace and working copy

Confirm `.jj` exists at the checkout root. A directory under a bare repository can resolve to the bare workspace without being a workspace itself. In a non-colocated workspace, a Git-based check can see the bare repository or no files. Verify its input count and use `jj file list --ignore-working-copy -r @` or a filesystem walker when appropriate. For a full non-colocated workspace at a verified destination, use `jj -R <repo> workspace add --no-colocate --sparse-patterns full --name <name> -r <rev> <path>`. The default copies sparse patterns from the current workspace, so an empty sparse checkout otherwise produces an empty workspace. Confirm the new workspace contains the expected files before running checks.

Use `jj diff --git` to inspect current on-disk edits before selecting paths. Ordinary jj commands snapshot the working copy into `@`; read history with `--ignore-working-copy` when a stale snapshot is acceptable. Use `jj file show --ignore-working-copy -r <rev> <path>` to inspect a revision without changing files. A change ID identifies a change across rewrites; a commit ID identifies one version.

## Identity and unattended commands

Before a first commit or rewrite, check `jj config get user.email` and `jj config get signing.key` against the repository's requirements. A missing signing key may be valid when signing is not required. Git's conditional configuration is not evidence of jj's effective identity. Check author, committer and signature on rewritten commits; a locally valid signature does not prove that a hosting service trusts the key.

Use `jj commit -m <message> <paths>` to commit selected paths without an editor; unselected changes move to the new working-copy commit. Give a message and paths to `jj split`; avoid interactive options and merge tools in unattended runs. For machine-readable history, use `jj log --ignore-working-copy --no-graph -r <revset> -T <template>`; use `--git` for a parseable diff rather than relying on a configured diff renderer.

## History and recovery

Choose the scope of a rebase explicitly: `jj rebase -r <rev> -o <dest>` moves the selected revision and rebases its descendants onto its former parent; `jj rebase -s <rev> -o <dest>` includes descendants; `jj rebase -b <rev> -o <dest>` selects the branch relative to the destination. Inspect the result, because each rewrite can change descendant commit IDs and create conflicts.

To move only selected files between mutable revisions, use `jj squash --from <src> --into <dest> <paths>`; in unattended runs, pass `-m <message>` or `-u` (`--use-destination-message`) to avoid opening an editor when both revisions have descriptions. Inspect the affected revisions afterwards.

After an interrupted or unexpected operation, inspect `jj op log --ignore-working-copy` and `jj evolog --ignore-working-copy -r <change>`. Compare the old and current content before using `jj restore --from <old> --into <change> <paths>`; omitting paths restores the entire tree. Apply CLAUDE.md's shared-copy and recovery permissions.

When a revset must identify one commit, wrap it as `exactly(<revset>, 1)` so an empty or multiple result fails before a multi-revision operation. In shared repositories, inspect `jj log --ignore-working-copy -r 'divergent()'` for concurrent rewrites that produced distinct commits with the same change ID.

Before `jj absorb <paths>`, inspect the hunks with `jj diff --git`; afterward inspect the destination revisions with `jj op show -p`. Absorb moves each eligible hunk to the closest mutable ancestor that last changed its lines and leaves ambiguous changes in the source.

## Conflicts

After a rewrite, inspect `jj log --ignore-working-copy --no-graph -r 'conflicts()'` and assess the affected range. A rewrite can record conflicts and exit 0. Resolve working-copy conflict markers in the file and snapshot the result. For a whole-file resolution, `jj resolve -r <rev> --tool :ours <path>` selects side 1 and `:theirs` selects side 2; check the intended side first. Recheck descendants and the intended outgoing range before pushing.

## Bookmarks and pushing

Inspect `jj log --ignore-working-copy -r 'trunk()'` before using it as a range boundary: its target depends on configuration. A bookmark remains on its commit when a child is created. Inspect `jj bookmark list --all-remotes --ignore-working-copy`, including conflicts, before choosing a target. Fetch an explicit branch and remote with `jj git fetch --remote <remote> --branch <branch>` before depending on its current remote state.

Jujutsu does not run Git hooks; run the project's checks separately. Inspect outgoing changes, identities and conflicts, then preview `jj git push --remote <remote> --bookmark <bookmark> --dry-run`. When authorized, omit `--dry-run` to push that bookmark. A preview does not authorize a non-fast-forward push. jj 0.48 rejects conflicted commits by default; do not bypass the rejection to obtain a green push.
