---
argument-hint: [task-description]
description: Implement a task and verify it. Use when the scope is understood.
disable-model-invocation: true
---

Implement the requested task, verify it, and land it as CLAUDE.md hard_rules allows.

## Prepare

1. When /define wrote a specification file for this task (the path its "Specification file" names), read it and
   treat its decisions as settled: follow its task breakdown, and leave a task it lists as blocked undone until the
   user resolves the blocker.
2. Run `jj status` first when you will need to tell your changes apart from existing ones at the end.
3. When the work will ship as a pull request, compare the planned diff with the repository's PR size guideline, or
   the median of its recent merged pull requests. When it is larger, propose a split and wait for the user's
   decision before implementing.

## Implement

1. Settle types and data paths before logic, as the code-design skill's "Types and paths before logic" describes.
2. Before removing or migrating a definition, search for the identifier itself, including declarations, comments,
   and test doubles. Before adding a member to a family, follow the investigation skill's "Tracing registration
   before concluding absence".
3. Verify behavior in the form the testing skill's "Choosing the method" selects, including any model check or proof
   it requires. For a defect a test can reproduce cheaply, write that test first and watch it fail (the testing
   skill, "Failing test first"). Before a refactor, pin the current behavior (the testing skill, "Pinning behavior
   before a refactor"). A user instruction not to write tests takes precedence. Document changed public behavior.
4. When the task commits, put structural changes (refactors) and behavior changes in separate commits: reverting a
   structural commit must leave behavior unchanged. Create and split commits with jj, passing explicit paths. The
   pull-request skill's "Commits" governs how a whole pull request is split.
5. When the change alters a UI, decide what the specification left open with the ui-design skill, and check the
   result through its "Rendering and looking" and "Handing off for review" before calling the work done.

## Verify

1. Run the check each task names, then the repository's canonical gate, as the execution-workflow skill's
   "Verifiable units" describes.
2. For behavior this machine cannot run, search the existing helpers, scripts, and configuration for a fixture,
   in-memory adapter, or substitute backend, and report the search and the remaining gap.
3. Brief the verifier that CLAUDE.md delegation calls for as the review skill's "Reviewer brief" describes, with the
   lenses from "Lenses" that the change touches (security for a security or data change). Reviewers on different
   lenses may run together. Fix each finding they return, or have it refuted by an independent checker as the
   review skill's "Refutation" describes, and rerun the checks after each fix.

## Finish

Run the ai-slop-detector skill over everything you wrote, and the technical-writing skill's "Cold read" when prose
for other readers changed, then land the work.

Reply with the changed paths, the checks run with their results (including new files), the review lenses checked,
any acceptance criterion left uncovered, and the weakest consequential claim with what would confirm it.
