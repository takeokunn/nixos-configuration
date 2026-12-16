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
  or the running command (such as /define for a visual design) asks for a design, and use the agent the user named.
- `delete_project` and `delete_file` are denied. Ask the user to delete from the web UI instead.

## Generating a screen

The `designSystemId` in `~/.od/app-config.json` does not reach runs started through MCP: every MCP run belongs to a
project, and the daemon applies the app-wide default only to a run with no project. A project created without
`designSystem` runs without one. Follow these steps in order. A "product with its own stylesheets" is a repository
that defines its design tokens as CSS custom properties; steps marked "own stylesheets" apply only to it.

1. Own stylesheets: find the file that defines the tokens and the file that defines the component classes. If either
   does not exist, stop and ask the user. Choose `<id>` as the repository name in lowercase letters, digits, and hyphens,
   and `<product>` as its display name, and keep `<product>` for step 6. Run `open-design-register <id> --name <product>
   --tokens <tokens.css> --components <components.css>`. The command writes `~/.od/design-systems/<id>/`: the tokens
   copied verbatim, and a `DESIGN.md` listing every token and component class, marked published. The daemon rereads
   that directory on each request, so no restart is needed. Do not use `open-design design-systems import-local`
   instead: it replaces token names it does not recognize with defaults, so the product's colors and fonts are lost,
   and it leaves the system as a draft, which the daemon silently ignores.
2. Call `create_project` with `skill: "frontend-design"` and `designSystem: "user:<id>"` when you registered
   stylesheets in step 1, otherwise `designSystem: "default"` (the built-in default design system).
3. Call `collect_brief`, wait for the user to complete it, then call `confirm_brief` and keep the returned brief for
   step 5.
4. Own stylesheets: copy the product's real sources into the project with `write_file` under `reference/`: the
   stylesheets, the UI components the screen will need, the app shell and navigation (sidebar, route nesting), and the
   existing screen of the same kind (list, detail, form, dashboard). If none exists, copy the closest one and say so in
   the prompt.
5. Call `start_run` with `skill: "frontend-design"` and `agent` set to the agent the user named; if none, ask which
   agent from `list_agents`. The prompt contains:
   - the confirmed brief;
   - the user's task from start to finish: if the user has not decided what to do, the screen lets them choose an item
     and then an action; if the flow is decided, it shows one entry and reveals later steps as the user reaches them;
   - for each loading, empty, error, permission, and populated state: what the user sees, what they can operate, and
     where they go next;
   - own stylesheets: each `reference/` file named as the source of truth, with the requirement to use the product's
     tokens, palette, type scale, app shell, navigation hierarchy, and component classes, and its real field labels,
     options, and names. Spacing and density stay within the token scale.
6. Own stylesheets: confirm that the design system reached the run. `get_run` reports `designSystemId: null` even
   when it did, so take one token name from the registered `tokens.css` (for example `--color-accent`) and run
   `sqlite3 -readonly ~/.od/app.sqlite "select instr(prompt_bundle_text, '<token name>') from strategy_task_executions
   where project_id = '<project id>'"`. The result must be above 0 once the run has started. If it is 0, check steps 1
   and 2 and start a new run instead of refining this one.

## Refining a screen

The user's request for the design also covers up to two revision runs. After each successful run, with `<work>` a
scratch directory outside the repository:

1. Pull the bundle with `get_artifact` and write it to `<work>/run-<n>/`; the next run overwrites the project's files.
   `<entry>` below is the bundle's entry file, usually `index.html`.
2. Run `open-design lint <work>/run-<n>/<entry> --json`. With Google Chrome installed, also run
   `open-design-measure <work>/run-<n>/<entry> <work>/run-<n>/screen.png`; without Chrome, skip it and say so in the
   report. The measurement prints JSON with overlaps, clipped text, horizontal overflow, console errors, and axe
   violations. Own stylesheets: add `--tokens <tokens.css> --tokens <components.css>`, the files registered in step 1,
   and the JSON gains `conformance`: `offPalette` and `offFonts` list the colors and first font families of the
   rendered page that the stylesheets do not define, and `conformant` is `true` only when both are empty. The check
   allows the colors of one theme at a time, so a page that mixes two themes is reported. It checks the colors of text, backgrounds, borders, outlines, shadows, gradients, SVG fills, strokes and gradient stops, and filters, and the first font family of text; it does not check `border-image`, images, `::selection`, or `::marker`, and a page whose tokens name no font is not font-checked; if `offPalette` holds only
   the other theme's colors, ask the user before revising.
3. Inspect the screenshot against the brief and, for own stylesheets, its reference screens: hierarchy, grouping, the
   next action, clipping, and visual consistency.
4. Stop when the measurement shows no overlaps, no clipped text, no horizontal overflow, no console errors, and no
   serious or critical axe violations, and the screenshot needs no change. For own stylesheets, also require
   `conformance.conformant` to be `true`. Otherwise call `start_run` in the same project: quote the JSON findings
   verbatim, describe each visual finding in one sentence, and name the `reference/` files again; then repeat from refinement step
   1. After the second revision, measure once more and report what remains. If a run fails, report it and do not retry
   without asking the user.

## Bringing an artifact into a repository

Pull the bundle once with `get_artifact` (or reuse the one from refinement step 1) and write the files to the path the user names, or ask. For a file format the daemon
renders rather than stores, export it: `open-design export <file> --project <id> --format <html|pdf|image|pptx> --out
<path>`. Check HTML with `open-design lint <file> --fail-on p1`, which exits 1 on findings at or above that priority.
