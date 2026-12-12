---
name: testing
description: Use when designing, running, or judging tests, including regression cases, fixtures, asynchronous behavior, and false-green suites.
---

## Whether a test should exist

Identify the contract, a credible regression, existing coverage, and the boundary that observes the behavior. Choose one primary test at that boundary; add another layer for a distinct risk. Classify suites by the real boundary crossed and give each file one discovery route. Prefer a case-table row to a duplicate test. Coverage numbers alone do not identify the regression caught.

Before deleting a test, record the failure it detects, remaining evidence, callers, collateral removals, and validation command. Preserve the only protection for a public API, format, migration, security property, or observable ordering. Slowness or static inspection alone does not justify deletion.

## Failing test first

When a bug has a cheap test path, write a regression test before the fix and observe it fail for the reported reason on the unfixed code. For requested test-first work, cover the intended behavior before implementation. Implement the fix and rerun the same test; report an unobserved red as a verification gap. Keep existing behavior tests green. Where the repository requires properties instead of example tests, treat the unfixed code as a broken variant (see "Property strength") and observe the property fail on it for the reported reason.

## Pinning behavior before a refactor

Capture relevant existing behavior at its observable boundary before changing structure. Run the characterization tests on the original and refactored code. Preserve intentional behavior, including errors and ordering, and name any behavior deliberately changed by the task.

## Testing behavior, not implementation

Assert results and externally visible effects rather than internal call order or private helper structure. A behavior-preserving refactor should not require rewriting assertions. Use an independent expected value from a specification, fixture, or captured artifact; do not calculate it with the subject. Parse generated output using its real consumer where feasible.

## Designing cases

Cover normal and error paths, boundary values, invariants, and realistic adversarial inputs. Identify the wrong outcome each assertion rejects. For classification families use stable case IDs in failure messages and record skips with reasons. Use property-based inputs where an invariant applies across a domain, with a bounded generator, and judge the property by "Property strength". Check omission, null, and supplied values when the contract distinguishes them. Assert unrelated records remain unchanged.

Test operation-count guarantees across input sizes rather than relying on noisy elapsed-time assertions. When a change affects generated declarative output such as configuration or build results, build every affected output and confirm that removed items are absent from it.

## Property strength

A property, exhaustive enumeration, state exploration, or model comparison counts as evidence only after these checks. First, write at least one named broken variant, the simplest implementation that violates only the rule under test (a dropped guard, an off-by-one bound, a skipped cleanup), and observe the property fail on each; a variant that passes is a gap in the property. Second, name the states or input classes the rule depends on, such as empty, at capacity, or after a fault, and report how many runs reached each; a state reached zero times is unchecked. Third, for a stateful subject, choose each next action from preconditions on the model's current state, deliver pending responses and injected faults in every order the model allows, and evaluate the invariants in every reached state. A domain of one hand-picked input, a constant expected value, and an exploration that follows a scripted phase sequence with per-phase expectations are example tests, whatever runner executes them. Report the bound on the domain or exploration depth.

## Fixtures and doubles

Construct fixtures that meet every path precondition and use distinct values for distinct derived paths. Diagnose an empty result by tracing those guards before changing production code. Isolate persistence paths before loading the subject; use scenario-specific identifiers and remove only owned records. Save and restore all modified global state under guaranteed cleanup.

Use a production-declared seam when substituting behavior, and prove the double intercepts the intended call. Make it implement the observable contract, including ordering and destructive effects. For registry-driven dispatch, compare the exercised set with the production registry and assert a nonzero match. When no seam exists, drive the real object into the state that selects the branch.

## Asynchrony

Issue a stimulus once and poll authoritative state with a bounded wait. Retry the stimulus only when it is idempotent, deduplicated, or proven unapplied; a timeout alone does not prove it unapplied. Treat a ready flag as a barrier only if its contract includes the required durable effect. Settle dependent updates separately, and fix flaky settlement by strengthening the barrier rather than weakening assertions or extending tolerance.

## Whether a green suite proves anything

Inspect skips, early exits, worker completion, subprocess status, discovery registries, and actual loaded source. A wrapper or trailing pipeline may conceal a failure. Compare test manifests with files and report exclusions.

Challenge assertions with a concrete wrong result. Detect unconditional truth, exhaustive disjunctions, stimulus echoed as output, ambiguous substring matches, expected values derived from the subject, and doubles replacing the component under test. When practical, introduce a reachable contract-breaking mutation in an isolated copy and verify the test fails; report its scope and surviving mutations without generalizing from one result. A property needs this check every time, through the broken variants that "Property strength" requires.

## Tooling traps

Check runner configuration, stale compiled artifacts, and source resolution when results contradict the diff. Verify the launched service owns the expected port and UI startup state is explicit. Use the actual build toolchain for build claims; lint and parsing alone prove narrower properties. Distinguish missing environment prerequisites from violated project-controlled expectations.
