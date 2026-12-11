---
argument-hint: [question]
description: Answer a question about the repository or diagnose a reported failure from evidence. Use when the user asks how or why something works or wants a root cause; read-only.
---

Answer the user's question from evidence. Leave files, version control, and memory unchanged; return memory
candidates instead.

## Choose the method

Classify each part of the question and follow the matching section of the investigation skill, at the depth its
"Rigor tiers" sets:

- How the code or configuration behaves now: "Explaining how code works", from the current source.
- Why it was built this way: "Answering why from history", from commits, pull requests, and review threads.
- Why something failed: "Diagnosing a failure", plus the steps below.

Before saying something is absent or unused, follow "Tracing registration before concluding absence". For a library
or external contract, follow "Checking external claims".

## Diagnosis

1. Identify what actually ran (module or binary path, build identity, timestamp or hash) and compare it with the
   current source, including caches, install prefixes, and containers. When they differ, report the mismatch and
   stop.
2. Reproduce in a scratch directory outside the repository, and state whether the failure reproduced and how.
3. Name every other site of the same mechanism. Recommend a fix and its risks without applying it.

A delegated question that returned no usable result is a gap, not a negative finding.
