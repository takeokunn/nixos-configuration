---
name: code-design
description: Use when comparing design alternatives or shaping domain state, types, shared state, and idempotent operations before implementation.
---

## Comparing design shapes

Describe at least two viable shapes against the same requirements, ownership boundaries, failure cases, and evidence. Give each piece of mutable state one owner. Trace dependencies from actual calls and data flows, including external consumers, rather than directory names. Name the tradeoffs, unknowns, and a discriminating experiment when evidence does not select a shape.

## Types and paths before logic

Before implementing behavior, identify the types, entrypoints, data path, persistence, and observable outcomes. Establish invariants and the point at which each operation commits. Map retry, partial failure, and recovery paths to their owner; an indeterminate result is not proof that an operation did not happen.

## Modeling the domain

Represent distinct states as data with explicit valid transitions. Use types that make impossible combinations unrepresentable when the language supports them. Separate domain facts from presentation and transport details, and preserve the contracts of existing consumers.

## Parsing at the boundary

Parse external representations into domain types at the boundary. Use the trust-boundaries skill for validation and authority.

## Reader load

Keep logic close to its responsibility and make data flow visible. Inline a wrapper called from one place when it adds no meaningful contract or independently useful name. Extract a function when it names a coherent responsibility and reduces the reader's work. Remove code made unreachable by the change after tracing dynamic and external callers.

## Separating shared state

Give concurrent writers separate state when possible, then combine results through an explicit owner. When sharing is necessary, define serialization, isolation, and recovery for interruption and concurrent updates. Check that readers cannot observe an invalid intermediate state.

## Idempotent operations

Compute the required change from current observed state, not an assumption about the previous attempt. Make retries converge, including after interruption or an unknown outcome. For file replacement, write and validate a temporary file on the target filesystem, then rename it into place; define cleanup and durability when required by the contract.
