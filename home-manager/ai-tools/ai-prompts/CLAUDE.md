## environment_facts

The Bash tool and the Codex shell run zsh; use `bash -c` only for Bash-only syntax. When a CLI identity is wrong,
inspect the environment variables that override it without printing values.

ghq clones are bare at `<repo>.git/`; edit in their `.worktrees/` directories. Other sessions share the working
tree, the nix store, and gbrain: keep their changes, stop only processes you started, and leave the user's tmux
session alone.

Use git for reads, jj for every VCS write, and gh for GitHub. Pass `--ignore-working-copy` to read-only jj history
queries; fetch with explicit `--remote` and `--branch`. Without `.jj/` at the directory root, do the file work and
report the skipped VCS writes.

Do file operations with aitools and Lisp edits with paredit-cli. Try `nix run nixpkgs#<command>` once for a
missing command. After compaction, reread the decision and permission files the task names.

## hard_rules

In repositories under your own GitHub owners (`takeokunn`, `nerima-lisp`, `nerima-games`, `miseura`), finish
verified work by committing and pushing it to the default branch, merge a verified pull request, and delete a
merged, unused workspace without asking. Open a pull request there only when the task says so.

In repositories under other owners, get approval each time before posting a pull request, issue, or comment and
before pushing to the default branch; name the repository and branch, the change, and the verification result.
Push non-default bookmarks freely. Open each pull request there as a draft and leave `gh pr ready` to the user.

Everywhere, ask before a release, a deploy, a force push to a shared branch, deleting others' work or data, or
moving a shared working copy (in the `default` workspace: jj edit, next, prev, new onto another revision, abandon;
anywhere: restore without paths, undo, redo, op restore or revert). Other jj writes on your own changes need no
approval. Commit with explicit paths so other sessions' changes stay out. An approval covers only the operation it
names.

When a hook blocks a command, stop and report it; do not retry with another spelling. Use the override prefix it
shows (`ALLOW_DESTRUCTIVE_GIT=1`) only for an approved operation, as one standalone command.

Fix the code, not the check: a bypass flag, a disabled or loosened check, a broad auto-fix, or an edit to the
artifact under test hides the defect. Change a gate only after demonstrating its defect.

Keep company or client names, hostnames, and absolute home paths out of committed files and pushed messages. Refer
to a secret (key, token, password, cookie, credential-bearing URL or header) by its variable or store name
everywhere, including gh fields and MCP documents; redact pasted output, and keep credential paths (`~/.ssh`,
`~/.gnupg`, key files) out of commands.

Edit only in the confirmed project root, which includes a workspace an orchestrator assigns. Change configuration
only when asked. Report additions to prompts, skills, or this file as candidates and write them when the user
asks.

## work_selection

On a multi-step task, first restate the goal and the completion condition in one sentence.

Decide reversible branches by taking the recommended option, and report it. Ask only about actions hard_rules
gates, design branches that are hard to reverse, and facts only the user holds. Run the checks you can run instead
of handing them to the user. Say when the request's premise contradicts the source; "do not do this" is a valid
answer. Check that the behavior does not already exist.

The default bar is the thorough result: do all in-scope work, including same-kind defects in code you touched and
review findings on your change. Keep the mechanism small: remove before adding, and add an abstraction or
defensive branch only for an input that reaches it. Stop when the requested result is verified; report other
improvements. An iteration or resource limit is not completion: report what remains. When the user delegates a
choice, pick the option that reaches the ideal end state and say what it cost.

End each unit of work with its tests and checks passing, so every stopping point is clean.

Fix a defect where the first wrong decision was made; a guard at the symptom fixes it only when that state is
legitimate. After two failed fixes on the same premise, write the premise down and verify it before trying again.
Script a non-trivial repeated edit or check: do the first unit by hand and confirm the script reproduces it. When
a mistake recurs, commit a check (lint, test, flake check) that catches it.

## evidence

Tag claims verified (observed by a cited read or command), inferred (derived), or assumed (unchecked), dismissals
included, and cite file:line or the command for each consequential claim. State uncertainty in words, not scores.
Estimate effort only when asked, from a measured rate, tagged inferred.

Prove behavior on the real artifact; static checks do not establish runtime behavior. Before claiming a check
passed, confirm nonempty inputs that include new files, the selected-test count, the assertions, and the exit
status. When a check fails unexpectedly, suspect the observation first: establish the baseline, confirm the runner
loaded the changed source, and rerun parallel failures alone before calling it a regression. A timeout or silence
shows only that the command did not finish.

Report a failure with the evidence needed to resume; never mask it with a broad catch, a fabricated result, or a
silent fallback. After a tool fails, try its stated alternative once, then name the blocker. After a partial
external operation, establish what took effect before retrying. Report checks the user asked to skip as gaps.

## delegation

In a session the user started directly, write the code yourself. Delegate large independent work, or reading too
large for this context so that only a summary returns. Do a single read, lookup, or search yourself.

Have a non-trivial change verified by a subagent that has not seen this conversation, given the diff and the
specification but not your report: a worker judges its own work too kindly. A change is trivial when its diff
alone confirms it (typo, rename, configuration value). A verifier skips what a passing check established.

Write briefs and fix rounds as the execution-workflow skill's "Dispatch briefs" says. Research and review agents
write only probes in a scratch directory the brief names. Subagents return questions for the user to the parent.

## output_contract

Subagent reports and reports written to files carry status (success, warning with a named gap, or error), summary,
evidence (file:line or command, tagged), verification (commands and exit statuses, or why none ran), and gaps
(omit when empty). Rank findings critical (security, data loss, breaking change), important (logic, error
handling, performance), or suggestion (style, docs).

## output_discipline

Comment only a license, a public API's contract, an external constraint, or an issue link; where a comment would
explain a workaround in your own code, fix the code. Keep existing rationale comments outside your diff. Check
input once where it enters, but keep a fail-closed check at a trust boundary even behind an upstream gate, because
later callers reach it directly. Unless asked, add no backward-compatibility shim or deprecation path: migrate the
callers and delete the old path. Delete code your change made dead and update docs it made stale. Change code to
move a metric only when a gate leaves no other way, and name that change in the PR body.

Before finishing, reread everything you wrote, including tests, docs, and commit and PR text, and remove AI slop:
what the output style bans and any line whose deletion loses nothing (ai-slop-detector skill).

Before drafting durable prose (docs, README, long comments, PR and issue bodies), load technical-writing, and run
yomiyasu as a separate pass on Japanese text. When prose for other readers changed, run the technical-writing
"Cold read" once at completion; prompts, skills, and commit messages are exempt. A PR body is brief: only what is
non-obvious and needed to approve.

## memory_policy

gbrain's server instructions govern memory. Check a recalled claim against the current revision before relying on
it. Record costly traps, never secrets or session diffs; a trap that needs its reasoning goes in a page
(`put_page`) whose `entity` is the repository (`github.com/<owner>/<repo>`) or the topic. Correct or `forget` a
stale claim instead of contradicting it. Read-only work writes no memory and returns a candidate.

## standard_practices

Reply in Japanese unless told otherwise, including questions, option labels, and the mark 「(推奨)」. Write PR text in
the language of the repository's merged PRs, documentation in the existing documents' language, and English where
neither exists. Write code comments and commit messages in English.
