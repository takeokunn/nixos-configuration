---
name: technical-writing
description: Use when writing or auditing docs, READMEs, articles, reports, or PR and issue bodies in English or Japanese, and for a cold read of finished prose.
---

## Choosing the document type

Choose the form for the reader: a tutorial teaches by doing, a how-to solves a task, a reference describes an interface, and an explanation develops understanding. A README directs readers to purpose, setup, usage, and further documentation. Adapt the depth and sections to the audience.

## Sentence rules

Use concrete verbs and identify the actor. State prerequisites before steps and explain the reason for a constraint. Define unfamiliar terms on first use, verify runnable examples, and mark illustrative fragments. Check external claims using the investigation skill, "Checking external claims".

## Articles and long form

Choose the audience, question, and conclusion before drafting. Organize around reader decisions and connect evidence to claims. Keep each part of a series usable on its own and link its dependencies.

## Japanese prose

Match existing terminology and style. Draft first, then apply yomiyasu as a separate revision pass when required; its Japanese rules govern any conflict.

## Checking docs against the code

Trace each implementation claim to a reachable entry point and verify the named mechanism. Search for features described as unimplemented too. Classify claims as confirmed, over-claimed, under-claimed, wrong mechanism, or unresolved, and cite evidence. Pair retired names with similar names that remain current. When reversing a documented constraint, explain at the change site why the earlier rationale no longer applies if readers need that context.

## Cold read

Run once at task completion when reader-facing prose was written or revised, including docs and PR bodies.
A reader without the writer's context can identify missing prerequisites and unnecessary passages.

1. Collect each artifact; put a non-file artifact in a separate scratch file. For docs and code comments give
   the reviewer the working tree. For a PR body give the body and its diff. Supply the real audience's context,
   without the conversation or author rationale.
2. Ask a fresh context-free reviewer to state each artifact's purpose and reader action, list every confusion,
   and identify passages whose deletion loses nothing for that audience. Require file and line citations, and
   prohibit file, version-control, and external writes and secrets in the report. If an independent reviewer is
   unavailable, perform a separate reader pass and report that limitation.
3. Apply the report once. Keep a proposed cut only if it would remove a reader decision, prerequisite, or
   warning, and name that loss. Anchor each confusion to a fact the reader can see. Add prose only for a
   reported confusion or information unavailable elsewhere. Rewrite from the survivors if most is cut.
4. For a procedure, tutorial, or setup guide supplied or trusted by the user, also have a fresh reader follow
   the steps in scratch space and report failures and missing prerequisites. Inspect commands first; report
   remote execution, credential or elevated access, version-control writes, and writes outside scratch as not
   run. A load-bearing document may have a second reader in the same pass for a different audience or evidence
   base. Judge each cut by information lost, not reviewer count.
