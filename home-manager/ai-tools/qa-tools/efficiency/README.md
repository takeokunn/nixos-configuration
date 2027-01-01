# AI efficiency experiments

Run one experiment per matched workload. As shipped, real-host trials and
efficiency measurements are pending.

## Verification and rollback

- Record the configuration revision and the previous Home Manager generation
  before an authorized trial. An installed-package smoke test can use synthetic
  input: `printf '%s\n' '{"diskBytes":0}' | ai-host` prints `"storage"`.
- Record package execution, real-host trials and measured effects separately.
  Include the command, input provenance, exit status and observation period.
  A synthetic result verifies invocation. Mark the real-host trial and effect
  as unmeasured until their own observations exist.
- Use a fresh shell for each Codex trial. Close the trial session and resume
  with the usual `codex` command to restore the normal condition. If an authorized
  Home Manager trial must be reverted, activate the recorded previous generation
  and check the commands available in a fresh shell.

## Inputs

Except for ai-codex, pipe one measurement to standard input (maximum 16 MiB).
An invalid or incomplete record exits 2. Keep raw logs local. Use only anonymous
stream IDs. A decision is a comparison result and never authorizes a change.

- ai-month accepts an object with start (YYYY-MM-DD), reset (the operator's list
  of affected dates), codex and claude. Each provider object holds daily from
  ccusage for the same 31 full days. Use ccusage codex daily and ccusage claude
  daily with --since, --until, --offline, --timezone Asia/Tokyo and --json.
  Supply only date, inputTokens, cacheCreationTokens, cacheReadTokens, outputTokens
  and totalTokens. No known reset interval means no split comparison.
- ai-dream takes the last complete Dream log segment from [cycle.synthesize] start
  through totals, including any subsequent failure or partial start. Verify the
  service resumed. A missing deferred count is unknown. Compare seven prior cycles
  before raising a time limit in an isolated instance. Never raise the spend limit.
- ai-codex accepts exactly one argument. normal keeps defaults, lean disables
  Playwright and Chrome DevTools for the child, and 120000, 200000 or 300000
  changes the compaction threshold. Check the effective tools in that session.
  Compare browser-free work with normal using Reinloom readMemoryUsage at startup
  and after the same task. Check browser tasks in normal only. Stop the trial if
  the host overrides these options or any other tool or protection changes.
- ai-local accepts freeBytes and labels. Record available bytes before loading
  the model. Use an approved local Ollama instance only when at least 48 GiB is
  available. Use 100 distinct synthetic examples, 20 important and 80 ordinary.
  Freeze labels first. Each pair is truth then prediction, so "10" is a miss.
  Discard the trial for missing answers. Never write results to memory.
- ai-host needs diskBytes from the startup volume. Below 256 GiB inspect totals
  for the package store, build trees, caches and session data separately. Do not
  sum hard links across trees or delete anything. Otherwise provide registered,
  connected, sameRevision, portable and allowed as booleans for one selected
  environment from listLinuxEnvironments. When all are true also pass availableBytes
  and needBytes with applicable limits included. A candidate still requires
  explicit clearance for data movement. Compare the same portable check in an
  existing authorized checkout, including setup and transfer. Keep Darwin tests
  local. If the environment is missing use local checks.
- ai-elapsed takes accepted, verified and intervals in milliseconds on one clock.
  Each interval is [phase, start, end]. Use setup, queue, model, fetch, build,
  test, review, rework, approval or external. Include retries. For unfinished
  work, set verified to null and supply observed on the same clock. The output
  reports its count and age separately. Keep overlapping phases and unclassified
  time separate from inference. An approval interval counts as approval time only
  when no other phase overlaps it.
- ai-outcome takes base and trial groups and a matched boolean. Match task pairs,
  revision, effort, model, reset status and gates before setting it. Record all
  exclusions. Each group contains days, seconds of observation, latencyMs samples
  of interactive response time, elapsedMs for every verified stream, and streams
  from readOrchestrationRunMetrics. Retain streamId, completionBasis, tokenUsage
  and reworkCount. Preserve unknown values. Include all work, even failed attempts.
  median2 is twice the median in milliseconds. speed judges elapsed time and
  decision judges throughput or token efficiency. Record the chosen primary
  metric before starting. Reject any regression in the independent safety checks.

## Primary outcome

Use ai-daily before adopting any experiment. Do not ask the operator to log
every interaction. Without pre-existing, consented active-time data, send
{"evidenceComplete":false}. Unknown means keep defaults. For a complete pair,
supply base and trial, each seven day records. List days in chronological order.
Match intake by weekday. Count each original request on its final acceptance
date within the same group. Reject carryover across conditions and remove
reopened acceptances until reverified. Each day uses weekday (Monday 0),
reset (boolean), requests (opaque original IDs mapped to workload strata),
accepted (verified original IDs) and intervention (active intervals in
milliseconds from Japan midnight split at day boundaries, including overhead).
Use globally unique pseudonyms. Record each accepted request once.
Set evidenceComplete, matched and followedSevenDays only on verified evidence.
The quality, budget, tail and rework booleans attest that checks and severity,
quota, end-to-end p95 and rework rate did not worsen. Absent evidence blocks
adoption. A local candidate from another command is insufficient.

## Release freshness

Resolve the upstream stable tag to its commit and compare the matching release
with the version in pkgs/gbrain/default.nix of takeokunn/nur-packages. Check
the pinned version and running service separately. Investigate persistent
mismatch after two scheduled updates. Never self-update or roll back the database.
