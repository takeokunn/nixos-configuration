---
name: testing
description: Use when designing, running, or judging tests, properties, model checks, or proofs, including regression cases, fixtures, asynchronous behavior, and false-green suites.
---

## Whether a test should exist

Identify the contract, a credible regression, existing coverage, and the boundary that observes the behavior. Choose one primary test at that boundary; add another layer for a distinct risk. Classify suites by the real boundary crossed and give each file one discovery route. Prefer a case-table row to a duplicate test. Coverage numbers alone do not identify the regression caught.

Before deleting a test, record the failure it detects, remaining evidence, callers, collateral removals, and validation command. Preserve the only protection for a public API, format, migration, security property, or observable ordering. Slowness or static inspection alone does not justify deletion.

## Choosing the method

A repository's own test rules (AGENTS.md, CONTRIBUTING.md, or a documented test policy) take precedence over this section. In a repository under your own GitHub owners (CLAUDE.md hard_rules), judged by the owner of the remote you push to, verify behavior with properties: generated inputs, bounded exhaustive enumeration, state-machine exploration, or comparison with a reference model written independently of the subject. Properties are also the default where a repository's rules require them. Write an example test only for behavior with no statable invariant, such as agreement with a fixed sample an external party defines. Use the repository's property tool; without one, add the language's established property library or enumerate a bounded domain in the existing test runner.

In your own repositories, model-check a design before implementing it when the change creates or alters the states, messages, or ordering of a protocol that has concurrent actors, retries, duplicated, lost, or reordered messages, or recovery after a crash; tuning a constant such as a backoff interval does not qualify. Write the design in TLA+ and check the invariants the requirement promises with TLC (`tlc` from nixpkgs' `tlaplus`) under small bounds, plus liveness where the requirement promises progress; change the design until TLC finds no counterexample. Commit the model with a check that runs TLC from the repository's flake or CI; where it has neither, commit a script beside the model that runs TLC and name it in the report. Make the implementation's state-machine property use the TLA+ model's actions and invariants, because TLC checks the model, not the code.

When you create or change the contract of a pure core whose failure is costly, such as cryptography, a codec or parser whose output others trust, a compiler transformation, or an authorization decision, state the contract in Lean 4 (`lean4` in nixpkgs) and prove it. Connect the proof to the code with a property that compares the implementation with the executable Lean definition; where no such comparison can run, report that the proof covers only the model. A defect fix that keeps the contract of such a core reruns its proof, or, where none exists, adds a property and names the missing proof in the report. Other pure functions need properties, not proofs.

In a repository under any other owner, a repository with no GitHub remote, or a fork whose changes go to another owner's upstream, use the test forms and tools the repository already has. Add no test library, model, or proof tool unless the repository or the user asks; name where one would help in the report instead. "Property strength" applies to every property you write, in any repository.

## Failing test first

When a bug has a cheap test path, write a regression test before the fix and observe it fail for the reported reason on the unfixed code. For requested test-first work, cover the intended behavior before implementation. Implement the fix and rerun the same test; report an unobserved red as a verification gap. Keep existing behavior tests green. Where properties are the default ("Choosing the method"), the regression check is a property: treat the unfixed code as a broken variant ("Property strength") and observe the property fail on it for the reported reason.

## Pinning behavior before a refactor

Capture relevant existing behavior at its observable boundary before changing structure. Run the characterization tests on the original and refactored code; where properties are the default, write them as a property that keeps the original implementation in the test code as a reference model and compares its results and observable effects with the refactored code. Preserve intentional behavior, including errors and ordering, and name any behavior deliberately changed by the task.

## Testing behavior, not implementation

Assert results and externally visible effects rather than internal call order or private helper structure. A behavior-preserving refactor should not require rewriting assertions. Use an independent expected value from a specification, fixture, or captured artifact; do not calculate it with the subject. Parse generated output using its real consumer where feasible.

## Designing cases

Cover normal and error paths, boundary values, invariants, and realistic adversarial inputs. Identify the wrong outcome each assertion rejects. For classification families use stable case IDs in failure messages and record skips with reasons. Where an invariant applies across a domain, use property-based inputs from the tools "Choosing the method" allows, with a bounded generator, and judge the property by "Property strength". Check omission, null, and supplied values when the contract distinguishes them. Assert unrelated records remain unchanged.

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
