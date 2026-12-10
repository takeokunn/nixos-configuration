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
- `start_run` spends the usage quota of the agent CLI it spawns, and a run takes minutes. Start one only when the user
  or the running command (such as /define for a visual design) asks for a design, and name the agent picked from
  `list_agents`.
- `delete_project` and `delete_file` are denied. Ask the user to delete from the web UI instead.

## Designing for an existing product

When the design is a screen or component of an existing product, it must follow that product: its design tokens,
components, layout, and navigation hierarchy. Without the source in the project, the run invents its own palette,
components, and labels. Before `start_run`:

- Copy the product's real sources into the project with `write_file`, under a directory such as `reference/`: the
  stylesheet holding the tokens, the UI components the screen will use, the app layout and navigation (sidebar, route
  nesting), and the existing screen closest to the new one.
- In the prompt, name those files as the source of truth: reuse their tokens and component classes, add no colors,
  fonts, or components of its own, and place the screen in the product's existing navigation hierarchy rather than a
  new one.
- Give the real domain values (field labels, enum options, model names) instead of letting the run make up
  placeholders.

## Bringing an artifact into a repository

Pull the bundle once with `get_artifact` and write the files into the repository yourself. For a file format the daemon
renders rather than stores, export it: `open-design export <file> --project <id> --format <html|pdf|image|pptx> --out
<path>`. Check HTML with `open-design lint <file> --fail-on p1`, which exits 1 on findings at or above that priority.
