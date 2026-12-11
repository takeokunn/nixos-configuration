---
argument-hint: [message]
description: Turn a request into an implementation-ready specification. Use when scope is unresolved before implementation.
---

Turn a request into an implementation-ready specification. This command is read-only except for the specification file below, the long-run plan folder below when the request is for a long run, the Open Design project of step 8, and probes in a scratch directory outside every repository: do not edit other files, write memories, or implement; return memory candidates instead (see CLAUDE.md memory_policy).

Use this command for ambiguous scope, meaningful alternatives, cross-file impact, or high-risk decisions. A factual question or a diagnosis belongs in /ask, and understood implementation in /execute.

## Method

Load requirements-definition, plus fact-check when external claims matter. Follow prepare → analyze → investigate → clarify → verify → document; this command's read-only boundary governs any broader skill permissions.

1. Separate the user's problem from their proposed solution. Identify subject, object, and operation. Establish Why, How, and What at the relevant levels: system/cross-cutting, data, interfaces, business behavior, then affected files.
2. Verify current capabilities at the target ref before promising feasibility. State an impossible requirement plainly.
3. Resolve every unknown before writing the specification, as the skill's Unresolved items section sets: investigate, fact-check, probe, adopt the recommended option, or ask. Do not end an investigation by recording an assumption.
4. Specify observable behavior, options, constraints, and load-bearing decisions, not invented function names or algorithms.
5. Prefer the minimum scope meeting the need. Compare simpler alternatives and phased delivery. Require three evidenced cases before generalizing a one-off need. Trace the full impact, including callers, migrations, API compatibility, and tests.
6. Delegate substantial independent exploration, architecture, or data questions read-only (see CLAUDE.md delegation). Reconcile an unresolved consequential disagreement (see the execution-workflow skill). Synthesize results rather than forwarding agent reports.
7. Record decision options with a recommended choice and concrete tradeoffs in the specification.
8. When the specification needs a visual design (a screen, page, or component layout), produce it in Open Design if its MCP tools are available, following the open-design skill, and cite the project and artifact in the specification. Without those tools, describe the layout in the specification and name the missing design as a gap.

### Questions

Ask only what CLAUDE.md work_selection names: a design branch that would be hard to reverse, an action visible outside this machine, and a fact only the user holds. Use the runtime's question tool when available and put the recommended option first. Investigate unknowns the repository can answer instead of asking. For every other branch, adopt the recommended option and record it in the specification with its tradeoff, so the user can overrule it before /execute. Record each answer too. A branch the user leaves open goes under Outstanding issues, and tasks depending on it are marked blocked.

### Signals to resolve

| Request signal | Establish |
|---|---|
| Proposed solution | Underlying problem and simpler alternatives |
| Desired behavior | Owner, threshold, and constraints |
| Regression | When it changed and other affected sites |
| “All” | Enumerated search scope and exclusions |
| Implied new capability | Dependencies, cost, and available primitives |
| “Just” or “simple” | Downstream callers, migrations, APIs, and tests |

## Specification

Include what the implementation needs and omit empty sections:

- Summary: problem, intended outcomes, and why they matter.
- Current state: verified capabilities and limitations.
- Functional requirements: stable identifiers such as FR-001, mandatory versus optional, and observable behavior.
- Technical specification: policy, affected surfaces, decisions, rationale, and rejected alternatives.
- Constraints.
- Test requirements: observable acceptance conditions, including failure behavior.
- Outstanding issues: only branches the user left open and items whose resolution needs access unavailable here, each with its priority, the steps tried with their evidence, why they stopped, and the action that would resolve it; omit when none remain.
- Task breakdown, written for an orchestrator that dispatches the tasks in parallel: phases, and per task the files it owns (no file in two concurrent tasks), its dependencies, its verification command, references, and constraints. Do not hide unknowns inside implementation tasks.

Add nonfunctional requirements only when applicable, an architecture diagram for meaningful multilayer relationships, and data/schema/API contract changes when relevant.

## Check before returning

Check that every factual premise the requirements rest on is verified and every Outstanding issue meets its definition above, that scope and feasibility are grounded, blast radius and a simpler alternative were considered, acceptance is observable, and each task is ready or names its blocker. Keep decision points that affect implementation; omit obvious restatements.

## Specification file

Write the final specification, including later revisions, to
`${XDG_STATE_HOME:-$HOME/.local/state}/specs/<repository name>/<YYYYMMDD>-<slug>.md`, outside every repository, and
name its absolute path in the reply. An orchestrator or a later session reads that file as the plan of record; a
specification that exists only in the conversation is lost when the context is compacted.

## Long-run plan folder

When the request is for a long run (an unattended run, or work expected to take more than a day), also write a plan folder, which the run reads and updates in place of the specification:

1. Copy `${XDG_DATA_HOME:-$HOME/.local/share}/reinloom-long-run/template/` to `<git-common-dir>/.reinloom/plan/<slug>/` with `cp -RL`, then `chmod -R u+w` the copy: the template files are read-only links into the nix store. `<git-common-dir>` is `git -C <repo> rev-parse --path-format=absolute --git-common-dir`. Never overwrite an existing folder; choose another slug.
2. Fill `README.md`: purpose, working directory, completion definition, the decisions with the option adopted and its tradeoff, constraints, and the specification file's path. Settle every branch that would need the user before launch: a long run asks no one after it starts.
3. Fill `items.md` from the task breakdown in the template's line format. Give each item a check command that exits 0 only when the item is done; split or reword a task until it has one. Put steps only the user can take (approvals, credentials, signing) in `preflight.md`, not `items.md`. For a run per stage, prefix item IDs by stage (`S1-`).
4. Put Outstanding issues in `pending.md`, and name in the reply each one that blocks launch.
5. Run `done.sh <working directory>` and confirm it exits nonzero: a folder that already reports done lets the run complete at once.
6. Fill the paths in `brief.md`, and name the plan folder's absolute path in the reply.

Reply in plain prose in the output style's form, with the specification and any design branches still open.
