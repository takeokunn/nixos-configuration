---
name: execution-workflow
description: Use when coordinating independent work, isolating a workspace, running unattended loops, handling CI failures, or judging completion.
---

## Dispatch briefs

Before dispatch, check the current tree for requirements already met and identify independent work. Give each agent a bounded objective, ownership and allowed paths, prohibited filesystem, version-control and external writes, secret handling, expected deliverable, and exact verification command. Name task decision and permission files, their precedence, and stop conditions; require rereading the files after compaction and reporting decisions. Give each concurrent writer a unique scratch path; record its base and recheck findings against the destination if bases differ. Collect and evaluate every report before finishing.

For an independent review use the review skill's brief. A fresh agent performing a correction receives the original brief and prior findings; resume an existing agent only when its retained state is needed. Runtime restrictions enforce scope where available; a prompt alone is not access control.

## Parallel shapes

A slice partitions independent work by nonoverlapping write sets. A race develops alternative solutions to the same problem in separate workspaces, then compares them against the same criteria. Size the group to the task. Shared-file edits and atomic multi-file changes remain one unit. Caller and callee can proceed independently only after their shared contract is written and their changes need not land atomically. Avoid parallel timing measurements when load can alter results.

## Reconciling reports

Check every report against its assigned question, source, and evidence. Resolve disagreements by reading the disputed artifact and testing competing claims, not by voting. Distinguish alternate implementations from composable changes. If a report is incomplete, inspect partial work and retry a narrow missing question within the task's limits; a missing report is not a clean review. For consequential conclusions use a different evidence base, not another persona over identical inputs.

## Verifiable units

State the unit's observable result, dependencies, and check before editing. Before an irreversible migration or infrastructure change, identify affected resources, rollback, and failure signals, and establish backup and compatibility evidence before destructive or incompatible steps. Where a compatible path exists, stage the change and validate it in staging before production; if rollback fails, report the state and manual recovery required. Freeze changes feeding a shared artifact before building it; a mixed-generation build cannot establish the result. Preserve shared build artifacts while other sessions use them. Run the narrowest check covering the changed contract, then the required integration or canonical gate.

## Workspace isolation

Use the jujutsu skill for workspace and revision operations. In Claude Code, omit automatic worktree isolation when assigning an existing checkout: it creates a different checkout. Inspect existing workspaces, ownership, base, and untracked changes before creating one. Use a verified base and an assigned destination, and establish the new workspace as the project root. Check inherited configuration and ignore rules. Distinguish ancestry from content when deciding whether work landed; squash merges may preserve content without ancestry.

## Concurrent sessions in one checkout

Avoid whole-tree formatting while others edit, inspect lockfile side effects, and commit only owned explicit paths. If a file interleaves another session's edits, leave it out and report it. Integrate scoped changes against current content rather than mirroring a worktree over a shared checkout. Confirm an earlier writer has stopped before reassigning its paths.

## Unattended loops

Before starting, define a checkable stop predicate, a no-regression condition, and an iteration limit. Make one change and one measurement per iteration. Discard only the loop's own candidate when it does not advance the predicate, and preserve the baseline and all other work. Never weaken the predicate to obtain a pass. A limit reached without the predicate is unfinished work.

## Pausing and resuming a session

At pause, record the objective, changed paths, decisions and authority, checks with results, unresolved work, and the exact first action on resume. On resume, reread task-named decision and permission files and inspect live state; rederive important claims from artifacts rather than relying on a prior summary.

## CI failure triage

Identify the exact commit and job; check whether a cancelled run was superseded. Read the failing log and classify the cause as product, harness, infrastructure, or credentials. A successful retry alone does not establish a fix. Report a permission or credential blocker without repeated retries.

## Cleaning up merged workspaces

For an authorized cleanup, establish ownership, merged content, and that the workspace is unused. Inspect tracked, untracked, and ignored files and confirm all work is preserved elsewhere before removal. Follow the repository's jujutsu procedure and applicable approval rules; an empty tracked diff alone does not prove deletion is safe.

## Definition of done

Name the canonical gate and exact checks; report failed, skipped, or unavailable checks. Distinguish static inspection, partial load, local execution, and clean CI. Verify generated bytes and new-file discovery where relevant. Report incomplete work and the next check rather than calling an iteration limit or a partial review complete.
