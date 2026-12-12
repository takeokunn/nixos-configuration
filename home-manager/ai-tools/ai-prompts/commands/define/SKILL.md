---
argument-hint: [message]
description: Turn a request into an implementation-ready specification. Use when scope is unresolved before implementation.
---

Turn the user's request into a specification an implementer can start from without asking anything. Write only the
specification file below, the long-run plan folder when needed, the Open Design project of "Investigate", and
probes and prototypes in a scratch directory outside every repository; leave other files, version control, and
memory unchanged, and return memory candidates instead.

When the request is a factual question or a diagnosis, answer it as /ask does. When its implementation is already
understood, tell the user to run /execute instead of writing a specification.

## Separate the problem

1. Separate the user's problem from the solution they proposed. Record the proposal as desired behavior, not as a
   fact about the current system, and look for a simpler way to solve the same problem.
2. Settle these request signals: "all" (enumerate the search scope and its exclusions), "just" or "simple"
   (callers, migrations, APIs, and tests downstream), a regression (when it changed and which other sites it
   reaches), an implied new capability (dependencies, cost, existing primitives), and a desired behavior (its
   owner, threshold, and constraints).

## Investigate

1. For each capability the plan depends on, cite where it exists at the target revision, or name where you
   searched without finding it. Feasibility is that list, not a score.
2. For an external library, service, or standard, follow the investigation skill's "Checking external claims".
3. Trace the impact on callers, migrations, API compatibility, and tests.
4. Close the investigation only when you can name the files and patterns the requirement builds on, the scope
   boundary, and any technical blocker or the checks that found none.
5. When the specification adds or changes a screen, settle its places, entries, and data states first, following
   the ui-design skill. When it needs a visual design and the Open Design MCP tools are available, produce the design
   there following the open-design skill and cite the project and artifact. Without those tools, describe the layout
   and name the missing design as a gap.

## Decide the design

1. Where real alternatives exist, compare at least two design shapes as the code-design skill's "Comparing design
   shapes" describes, giving each piece of state one owner.
2. When only running code can settle a branch (performance, an unfamiliar API, a UX feel), build two or three
   prototypes in the scratch directory and decide from what they show; for a UX feel, compare them as the ui-design
   skill's "Visual decisions" and "Rendering and looking" describe.
3. When the testing skill's "Choosing the method" calls for model checking a design, write the TLA+ model in the
   scratch directory and run TLC before writing the specification. Copy the model next to the specification file,
   record that path and the TLC result (invariants checked, bounds, distinct states, counterexamples) in the
   specification, and add a task that moves the model into the repository with its check.
4. Ask of every feature the specification adds beyond the user's request why it must exist and what the user
   experiences without it, and drop features with no answer. Generalize a one-off need only after three evidenced
   cases.
5. Specify observable behavior, options, constraints, and load-bearing decisions; leave function names and
   algorithms to the implementer.

## Resolve every unknown

Resolve each unknown by its kind before writing, including unknowns a resolution surfaces:

- A fact the repository holds: read until it is verified at file:line.
- An external claim: the investigation skill's "Checking external claims".
- Runtime behavior: a probe in the scratch directory.
- A reversible design branch: adopt the recommended option and record it with its tradeoff, so the user can
  overrule it before /execute.
- A hard-to-reverse design branch, an action visible outside this machine, or a fact only the user holds: ask,
  with the runtime's question tool when it has one and the recommended option first.

Rank questions by how much the answer changes the solution's shape, then how expensive a wrong answer is to undo,
then how much it moves the size of the work. Record each answer, check it against the investigation's findings,
and read the implementations the chosen option depends on.

## Write the specification

Omit empty sections.

- Summary: the request in one sentence, the problem, the intended outcome, and why it matters.
- Current state: verified capabilities and limitations.
- Functional requirements: an identifier (FR-001), mandatory or optional with the reason, and acceptance criteria
  specific enough to test. For a requirement involving state, ordering, concurrency, or recovery from a failure,
  state its invariants, its allowed transitions, and for each invariant the simplest broken implementation it must
  reject, so the user can judge correctness from the specification without reading the code.
- Non-functional requirements, when they apply: a measurable target, such as a latency percentile and threshold.
- Technical specification: each decision with its rationale, impact scope, and rejected alternatives, plus data,
  schema, or API contract changes.
- Constraints.
- Test requirements: map every requirement to an observable acceptance check, failure behavior included, in the
  form the testing skill's "Choosing the method" selects.
- Outstanding issues: only a branch the user left open when asked, or an item whose resolution needs access
  unavailable here (credentials, production systems, a paid or externally visible action) or whose probe failed.
  Give each its priority, the steps tried with their evidence, why they stopped, and the action that would resolve
  it, and mark each requirement that rests on it.
- Task breakdown for an orchestrator that dispatches tasks in parallel: phases, and per task the files it owns (no
  file in two concurrent tasks), its dependencies, its verification command, its references, and its constraints.
  Order the units so each ends with its checks passing, and give each the proof it needs: a test in the form the
  testing skill's "Choosing the method" selects, a check on the real artifact, or a measurement for a performance
  claim. When the work ships as pull requests, size each against the repository's PR size guideline, or the median
  of its recent merged pull requests. When one is larger, propose a split and ask the user before finalizing the
  breakdown.

A premise still assumed at handoff cannot support dependent tasks: list those tasks as blocked, apart from the ready
ones.

## Check before returning

Check that every factual premise is verified or its dependent tasks are listed as blocked, every Outstanding issue
meets its definition, a simpler alternative was considered, acceptance is observable, and each task is ready or
names its blocker. Then run the ai-slop-detector skill and the technical-writing skill's "Cold read"; the
specification counts as prose for other readers.

## Specification file

Write the specification, and every later revision, to
`${XDG_STATE_HOME:-$HOME/.local/state}/specs/<repository name>/<YYYYMMDD>-<slug>.md`, outside every repository, and
name its absolute path in the reply. `<repository name>` is the repository's name without a `.git` suffix, and
`<slug>` is a short kebab-case name for the task. Orchestrators and later sessions read that file as the plan of
record, except that a long-run plan folder supersedes it for the run it prepares.

## Long-run plan folder

For an unattended run or work expected to take more than a day, also prepare a plan folder that the run reads and
updates in place of the specification:

1. Copy `${XDG_DATA_HOME:-$HOME/.local/share}/reinloom-long-run/template/` with `cp -RL` to
   `<git-common-dir>/.reinloom/plan/<slug>/`, then `chmod -R u+w` the copy; template links point into the read-only
   Nix store. Find `<git-common-dir>` with `git -C <repo> rev-parse --path-format=absolute --git-common-dir`.
   Never overwrite an existing folder; choose another slug.
2. Fill `README.md` with the purpose, working directory, completion definition, decisions and tradeoffs,
   constraints, and specification path. Settle decisions requiring the user before launch; the run cannot ask.
3. Fill `items.md` from the task breakdown using the template's format. Each item needs a check command that exits
   0 only when it is done; split or reword tasks until they have one. Put user-only steps such as approvals,
   credentials, and signing in `preflight.md`. Prefix item IDs by stage for a run per stage.
4. Record Outstanding issues in `pending.md` and name launch blockers in the reply.
5. Run the plan folder's `done.sh <working directory>` and confirm it exits nonzero, so the run does not start
   already complete. An exit 0 means every item is already marked done with a passing check; unmark the item or
   fix its check.
6. Fill the paths in `brief.md` and include the plan folder's absolute path in the reply.
