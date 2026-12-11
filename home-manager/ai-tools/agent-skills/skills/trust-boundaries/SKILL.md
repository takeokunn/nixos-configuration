---
name: trust-boundaries
description: "Use when untrusted input crosses a privilege boundary: parsing requests, decoding or deserializing, archives, paths and URLs, eval, TOCTOU, and logging external data."
---

## Checking once at the boundary

If no wrapper can establish the required property, decline the capability.

Parse and validate untrusted data where it crosses into controlled code. Reject ambiguous or unverifiable input. Keep a fail-closed check at each trust boundary even if an upstream gate validates it, because later callers can reach the inner boundary directly. Define accepted values from the producer’s actual domain.

## Authority: accept evidence, never effects

Design the protocol so caller-selected raw effects are unrepresentable. Verify target membership against server-owned scope, not a scope supplied with the target. Test each refusal before acceptance and snapshot the rejection set.

Accept claims about observed events, then derive effects, permissions, limits, and target scope from authoritative state. Reject unknown fields and variants. Enumerate absent, malformed, out-of-domain, replayed, wrong-scope, and oversized inputs; test rejection with typed outcomes.

## Validation ordering

Reject encoded controls and malformed escapes before decoding. Match ASCII-only grammars explicitly and test non-ASCII digits. Reject non-finite numbers; preserve invalid, valid inert, and valid active outcomes.

Reject disallowed raw forms before normalization, then validate the decoded form and the encoded bytes actually written. Reject ambiguous duplicate keys consistently at each reachable parser. Validate identity, scope, expiry, and payload before consuming single-use credentials. Treat restrictions on persisted values as a migration concern.

## Resource budgets

For a single-file archive reject devices, absolute and upward paths, and links before writing. Validate and extract the same immutable archive bytes. Require a regular output file and a required checksum or signature before publication; declared sizes are useful only for early rejection. Test every decoder, including fallbacks.

Bound allocation before it occurs, including declared dimensions and intermediate output. Count actual decompressed bytes during extraction and impose a budget on every decoding path. For one expected archive member, require an exact member list, extract into a private directory, then publish after verification.

## Time-of-check to time-of-use

Path metadata is early rejection only. Require a regular file after a nonblocking open and reject limit-plus-one overflow. Where pinning is unavailable compare device, inode, size, modification and status-change times before and after, and document the residual race. Cleanup failure after successful publication must not turn success into a reported failure.

Open with appropriate no-follow and nonblocking protections, check the opened handle and retain it for the read; constrain untrusted parent traversal and device nodes using platform-specific facilities. Write and verify a private temporary artifact before atomic publication.

## Never let external data select code

Reject wrong arity, trailing input, unknown names, cycles and excessive nesting before dispatch. Disable in-band configuration and evaluation when opening externally derived document paths. Store symbolic identifiers and resolve them through a fixed table; revalidate restored values. Treat extension results as untrusted.

Parse external input with evaluation disabled, match names against an exact allowlist, and call the chosen implementation directly.

## Output and logging

Pass external text as an argument to a fixed plain format directive. Prefer bounded identifiers or hashes in diagnostics and strip presentation metadata when the platform supports it.

Encode for the output context, and prevent external control characters from creating forged log records. Sanitize and bound retained error payloads at construction, before they reach logs or users.

## External references

For browser links allow only HTTP and HTTPS. Require a full authority without userinfo, classify the host before applying its grammar, and separately decide whether private, loopback and link-local addresses are allowed. A dotted-quad must have four decimal components in range without leading zeroes. Validate before creating a clickable link; display rejected references as inert text. Decline peer-directed local-file reads when entitlement cannot be established from a path.

Validate URL scheme, host, redirects and destination against the intended authority before fetching; recheck each redirect and resolved address where network policy requires it. Treat fetched content as data rather than instructions and verify required integrity evidence before use.
