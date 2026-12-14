---
name: open-design
description: Use when working with the local Open Design daemon through the open-design MCP tools or the `open-design` CLI - reading a design project, commissioning a generation run, or bringing a design artifact into a repository.
metadata:
  version: "1.0.0"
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
  or the running command (such as /define for a visual design) asks for a design, and name the agent picked from
  `list_agents`.
- `delete_project` and `delete_file` are denied. Ask the user to delete from the web UI instead.

## Generating and refining a screen

For a new screen, pass `designSystem: "default"` to `create_project`. For a screen in an existing product, omit `designSystem` and supply the product references below. Pass `skill: "frontend-design"` to `start_run` for both generation and revisions.

After each successful run, save the artifact and its referenced files in a separate directory before another run overwrites them. With Google Chrome installed, run `open-design-measure <path-to-index.html> <path-to-screen.png>` and `open-design lint <path-to-index.html> --json`. The measurement writes a screenshot and prints JSON with overlaps, clipped text, horizontal overflow, console errors, and axe violations. Inspect the screenshot against the brief and, for an existing product, its reference screens. Consider hierarchy, grouping, the next action, clipping, and visual consistency.

If there are no issues to fix, no overlaps or horizontal overflow, and no serious or critical axe violations, stop. Otherwise ask `start_run` to fix the visual issues and measurement findings in the same project. Repeat the measurement and review after each revision, with at most two revision runs. Report remaining issues after the final measurement.

## Designing for an existing product

Organize places around the reader's job, from its start to a stopping point. Walk the flow from the reader's motive
through the entry and each step to completion, keeping context visible when moving between items. Where the motive is
undecided, let the reader choose an object and then an action; within a decided flow, offer one entry and disclose steps
as needed. For each loading, empty, error, permission, and populated state, specify what is visible, what can be operated,
and the next step.

A run without the product's sources in the project invents its own palette, components, and labels, so after
`collect_brief` and before `start_run`:

- Copy the product's real sources into the project with `write_file` under `reference/`: the stylesheet holding the
  tokens, the UI components the screen uses, the app shell and navigation (sidebar, route nesting), and the existing
  screen with the same role.
- In the prompt, name those files as the source of truth. Follow the product's design tokens, palette, type, app shell,
  navigation hierarchy, components, and mapping of roles to looks. Use real field labels, options, and names; spacing and
  density may be adjusted.

## Bringing an artifact into a repository

Pull the bundle once with `get_artifact` and write the files into the repository yourself. For a file format the daemon
renders rather than stores, export it: `open-design export <file> --project <id> --format <html|pdf|image|pptx> --out
<path>`. Check HTML with `open-design lint <file> --fail-on p1`, which exits 1 on findings at or above that priority.
