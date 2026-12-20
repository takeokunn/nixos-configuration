---
name: open-design
description: Use when working with the local Open Design daemon through the open-design MCP tools or the `open-design` CLI - reading a design project, commissioning a generation run, or bringing a design artifact into a repository.
metadata:
  version: "1.1.0"
---

The open-design MCP server's own instructions cover the read tools and the brief/run flow. This skill adds what holds
only on this machine.

## Where it runs

The daemon runs only on the Darwin host, as the launchd agent `org.nix-community.home.open-design`, serving the web UI
and API at `http://127.0.0.1:7456/` with its data in `~/.od`. When the MCP tools are missing or fail, check the agent
with `launchctl list org.nix-community.home.open-design` and read `~/Library/Logs/open-design.log`. Do not stop or
restart it: other sessions may have runs in flight.

Open the UI at `http://127.0.0.1:7456/`, not `localhost`. With the daemon bound to 127.0.0.1, the `localhost` name is its
isolated preview origin: the UI's API calls from it get 403, and the UI falls back to the first-run onboarding.

The CLI is `open-design`. A bare `od` is `/usr/bin/od`, the octal dump.

## Before calling a tool

- Do not call `list_plugins`: it returns several hundred plugins and exceeds the tool output limit. Search instead with
  `open-design plugin search <query> --json`, or filter `open-design plugin list --json` with jq or the `--task-kind`
  and `--tag` flags.
- Do not call `list_skills` either: its result is about 200,000 characters and also exceeds the tool output limit. Read
  one skill with the MCP resource `od://skills/<id>/SKILL.md`, or filter the saved result with jq when the harness
  stored it in a file.
- `start_run` spends the usage quota of the agent CLI it spawns, and a run takes minutes. Start one only when the user
  or the running command (such as /define for a visual design) asks for a design, and use the agent the user named.
- `delete_project` and `delete_file` are denied. Ask the user to delete from the web UI instead.

## Generating a screen

The `designSystemId` in `~/.od/app-config.json` does not reach runs started through MCP: every MCP run belongs to a
project, and the daemon applies the app-wide default only to a run with no project. A project created without
`designSystem` runs without one. Follow these steps in order. A "product with its own stylesheets" is a repository
that defines its design tokens as CSS custom properties; steps marked "own stylesheets" apply only to it.

1. Own stylesheets: find the token and component stylesheets (stopping to ask if either is missing), choose `<id>` in
   `[a-z0-9-]+` and display name `<product>`, and run
   `open-design-register <id> --name <product> --tokens <tokens.css> --components <components.css>` to publish
   `~/.od/design-systems/<id>/` (`open-design design-systems import-local` clobbers unrecognized tokens and leaves a
   draft the daemon ignores). Verify light/dark token contrast with `open-design-formal contrast <tokens.css>` (`z3`,
   WCAG 2.2 SC 1.4.3 / 1.4.11) and any breakpoint specification with `open-design-formal layout <spec.json>`
   (Satisfiability modulo theories).
2. Load the `ui-design` skill to settle the one-sentence purpose (Von Restorff effect), memory-free screen split
   (Recognition rather than recall, List-detail layout), disjoint sum-type states (Make illegal states
   unrepresentable), and candidate count (two or three structurally distinct candidates on new or undecided layouts; one
   on localized edits; Method of difference).
3. For an existing repository, create a disposable worktree from the revision provided by the requester, or the head of
   the default branch if none was provided. For a ghq bare repository use `<repo>.git/.worktrees/od-<slug>`; otherwise
   use a sibling directory outside the shared working copy. With `.jj/`, run
   `jj workspace add --no-colocate --sparse-patterns full -r <revision> <worktree>`; otherwise run
   `git worktree add <worktree> <revision>`. Never import the shared working copy. Check a known repository file with
   `test -f <worktree>/<known-file>`, then run `open-design project import-folder <worktree> --skill frontend-design`.
   Add `--design-system user:<id>` only when step 1 registered it; otherwise omit `--design-system`. Use `search_files`
   on the imported project to find at least one token name before continuing. For a new screen without a repository,
   call `create_project` with `skill: "frontend-design"` and `designSystem: "user:<id>"` when step 1 ran, else
   `"default"`.
4. Call `collect_brief` with that project ID, wait for completion, and call `confirm_brief`.
5. Call `start_run` with that project ID (`skill: "frontend-design"`, user-named `agent` or ask from `list_agents`).
   For an existing repository, identify the repository paths for tokens, components, app shell, and the closest existing
   screen as binding sources in the prompt. Instruct the agent to read those paths and list the token names it will use
   before writing. Direct all output to a dedicated folder such as `od-design/<slug>/` and prohibit changes to existing
   files. Do not use a dot-prefixed folder or a directory excluded from listing, such as `out`, `build`, `dist`,
   `target`, `vendor`, or `coverage`.
   On new or undecided layouts, run two or three structurally distinct candidates (for an imported repository, use side
   chats via `open-design chat new --project <id> --json`, separate subfolders, and sequential runs), measure each per
   "Refining a screen" step 2, and record rejected
   candidates with reasons before refining. Pass the confirmed brief, one-sentence focal point, `ui-design` display and
   mutation states (Nielsen's response-time limits, Help users recognize, diagnose, and recover from errors, User
   control and freedom), spacing-based grouping (tighter internal spacing than external spacing; Law of proximity),
   `390×844` reflow (WCAG 2.2 SC 1.4.10), `24×24` CSS pixel targets (Fitts's law, WCAG 2.2 SC 2.5.8), non-color state
   and AA contrast (WCAG 2.2 SC 1.4.1 / 1.4.3 / 1.4.11), and the identified repository paths as binding tokens and copy.
6. When step 1 registered a design system, `get_run` reports `designSystemId: null` even when applied; verify delivery with
   `sqlite3 -readonly ~/.od/app.sqlite "select instr(prompt_bundle_text, '<token name>') from strategy_task_executions where project_id = '<project id>'"` (`> 0` once started, else recheck steps 1 and 3 and restart).
7. After every existing-repository run, inspect changes with `git status --porcelain -- . ':!.od-*' ':!od-design'` in a
   git worktree, or `jj diff --summary` in a jj workspace, excluding `.od-` paths and the dedicated folder from the
   latter output. The daemon's `.od-skills/`, `.od-frames/`, and `.od-prompt-*.md` are not violations. If any other
   path changed, reject the run; restore only those paths to their pre-run state with `git restore -- <path>` or
   `jj restore <path>`, and individually remove newly added paths identified by `??` or `A`. Leave the dedicated
   folder and `.od-` paths untouched. Tell the next revision run which paths were written outside the folder. If two
   successive revision runs write outside it, stop and record the issue in the plan for a skill revision.
   When repository tokens are CSS custom-property declarations, collect their names and check the dedicated folder's
   HTML and CSS for at least one `var(--<name>` reference to a declared token; reject the run if none is found.

## Refining a screen

Up to two revision runs are covered on the chosen candidate (`<work>` outside the repository, `<entry>` usually
`index.html`):

1. Pull the bundle with `get_artifact` to `<work>/run-<n>/` before the next run overwrites project files. For an
   imported repository, specify the project ID and the dedicated folder's entry path explicitly.
2. Run `open-design lint <work>/run-<n>/<entry> --fail-on p1 --json > <work>/run-<n>/lint.json`. With Google Chrome
   installed, run
   `open-design-measure <work>/run-<n>/<entry> <work>/run-<n>/screen.png --narrow-screenshot <work>/run-<n>/screen-narrow.png --dark-screenshot <work>/run-<n>/screen-dark.png > <work>/run-<n>/measure.json`
   (adding `--tokens <tokens.css> --tokens <components.css>` for own stylesheets; skip and report if Chrome is absent).
   It audits `1440×900` light, `390×844` light, and detected dark themes (`1440×900` dark) for overlaps, clipping,
   horizontal overflow, console errors, `<24×24` target-size violations, axe WCAG 2.2 AA violations, single-theme token
   `conformance` (excluding `border-image`, images, `::selection`, `::marker`, and fontless token sheets; ask before
   revising if `offPalette` holds only the opposite theme's colors), and overall `clean`.
3. Inspect `screen.png`, `screen-narrow.png`, and `screen-dark.png` (when `darkDetected` is `true`) against the brief,
   `ui-design`, and the relevant existing repository screens.
4. Stop when `open-design lint --fail-on p1` exited 0, `measure.json` has `"clean": true`, and captures need no change.
   Otherwise call `start_run` in the same project: quote both the `p0` and `p1` findings from `lint.json` and the
   failing viewport entries from `measure.json` verbatim, state each visual finding in one sentence, re-cite
   the relevant repository paths, and repeat from step 1 (measuring once more after a second revision; do not retry failed runs unasked).

## Bringing an artifact into a repository

Write `get_artifact` (or accepted `<work>/run-<n>/`, including `screen.png`, `screen-narrow.png`, `screen-dark.png`,
`measure.json`, and `lint.json` for a plan folder's `design/` contract; Design by Contract) to the target path. Export
daemon-rendered formats via `open-design export <file> --project <id> --format <html|pdf|image|pptx> --out <path>` and
gate HTML with `open-design lint <file> --fail-on p1`.

For an imported repository, save the accepted bundle in `design/`, or in
`${XDG_STATE_HOME:-$HOME/.local/state}/open-design/<repo>/<slug>/` if `design/` does not exist. Verify that the entry
HTML, `screen.png`, `screen-narrow.png`, `measure.json`, and `lint.json` are present and nonempty, as is
`screen-dark.png` when a dark theme was detected. Record the project ID in the plan or specification. Only after this
verification, remove the disposable workspace with `jj workspace forget od-<slug>` or `git worktree remove` and delete its
directory. The OpenDesign project remains, but its base directory no longer exists; do not reuse it. The saved bundle is
the source of truth.
