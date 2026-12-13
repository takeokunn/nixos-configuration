#!/bin/bash
# Stop hook, shared by Claude Code and Codex. Two checks over the documents (.md, .txt) changed during
# the turn that is ending:
#
# 1. Lint: prose-lint runs on each such file and the hits are passed back as additionalContext without
#    stopping the turn.
# 2. Cold read: when a changed Markdown file has no later Agent call in the transcript whose prompt
#    contains the file's path, the end of the turn is blocked once per session, naming the files and
#    asking for a cold read. The lint hits ride along in that reason.
#
# A changed file is one the work tree's status shows (git status, or jj diff of the working copy in a
# jj workspace without a git work tree) whose modification time is not older than the turn's first
# user message in the transcript. That catches writes through Bash redirects, aitools, and apply_patch,
# which a Write/Edit PostToolUse hook would miss. Files under /tmp, $TMPDIR, and any scratchpad or
# .reinloom/scratch directory are scratch and skipped; PROSE_STOP_SCRATCH_DIRS (colon-separated)
# replaces the /tmp and $TMPDIR part.
#
# Lint hits passed as additionalContext make Claude Code continue the conversation for one more turn,
# so the agent can fix the files; `stop_hook_active` true ends that, so the loop is bounded.
#
# Without a readable transcript (Codex may pass none) the turn's start is unknown: no file is linted
# and files are not narrowed by modification time, and the cold read check falls back to the marker
# alone, stopping once per session when any Markdown file outside scratch shows as changed. Any failure
# of the hook itself is written to stderr and lets the turn end.

set -uo pipefail

note() { echo "prose-stop: $*" >&2; }
done_quiet() {
        [[ $# -eq 0 ]] || note "$*"
        exit 0
}

IFS= read -r -d '' input
fields=$(printf '%s' "$input" | jq -r '[(.stop_hook_active // false | tostring), (.session_id // "" | tostring),
        (.transcript_path // "" | tostring), (.cwd // "" | tostring)] | join("\u001f")' 2>/dev/null) ||
        done_quiet 'unreadable hook input'
IFS=$'\x1f' read -r active session transcript cwd <<<"$fields"
[[ $active == true ]] && exit 0
session=${session//[^A-Za-z0-9_-]/}
[[ -n $session && -d $cwd ]] || exit 0
have_transcript=false
[[ -n $transcript && -r $transcript ]] && have_transcript=true

iso_epoch() { jq -rn --arg t "$1" '$t | sub("\\.[0-9]+"; "") | fromdateiso8601' 2>/dev/null; }
mtime() { perl -e 'print((stat $ARGV[0])[9])' "$1" 2>/dev/null; }

turn_epoch=0
if $have_transcript; then
        turn_start=$(jq -rn '[inputs
                | select(.type == "user" and (.isSidechain | not) and (.isMeta | not)
                        and ((.message.content | type) == "string"
                                or ((.message.content | type) == "array" and any(.message.content[]; .type == "text"))))
                | .timestamp] | last // empty' "$transcript" 2>/dev/null) || done_quiet 'cannot read the transcript'
        [[ -n $turn_start ]] || exit 0
        turn_epoch=$(iso_epoch "$turn_start") && [[ -n $turn_epoch ]] || done_quiet "bad turn timestamp: $turn_start"
else
        note 'no readable transcript; documents are not linted and the cold read check uses the session marker alone'
fi

# Changed paths, relative to the work tree root, one per line.
if root=$(git -C "$cwd" rev-parse --show-toplevel 2>/dev/null); then
        changed=$(git -C "$root" status --porcelain -z -uall 2>/dev/null |
                while IFS= read -r -d '' rec; do
                        printf '%s\n' "${rec:3}"
                        if [[ ${rec:0:1} == [RC] || ${rec:1:1} == [RC] ]]; then IFS= read -r -d '' _; fi
                done) || done_quiet 'git status failed'
elif root=$(cd "$cwd" && jj --ignore-working-copy root 2>/dev/null); then
        changed=$(cd "$root" && jj --no-pager --color=never diff --name-only -r @ 2>/dev/null) || done_quiet 'jj diff failed'
else
        exit 0
fi

IFS=: read -ra scratch_dirs <<<"${PROSE_STOP_SCRATCH_DIRS-/tmp:/private/tmp:${TMPDIR:-}}"
is_scratch() {
        local path=$1 dir
        case $path in */scratchpad/* | */.reinloom/scratch/*) return 0 ;; esac
        for dir in "${scratch_dirs[@]}"; do
                [[ -n $dir ]] || continue
                dir=$(cd "$dir" 2>/dev/null && pwd -P) || continue
                [[ $path == "$dir"/* ]] && return 0
        done
        return 1
}

files=()
while IFS= read -r rel; do
        [[ $rel == *.md || $rel == *.txt ]] || continue
        file="$root/$rel"
        [[ -f $file ]] || continue
        file="$(cd "$(dirname "$file")" && pwd -P)/$(basename "$file")"
        is_scratch "$file" && continue
        m=$(mtime "$file") && [[ -n $m ]] || continue
        ((m >= turn_epoch)) || continue
        files+=("$file")
done <<<"$changed"
[[ ${#files[@]} -gt 0 ]] || exit 0

hits=''
count=0
for file in "${files[@]}"; do
        $have_transcript || break
        rc=0
        out=$(prose-lint "$file") || rc=$?
        if [[ $rc -gt 1 ]]; then
                note "prose-lint failed with status $rc on $file"
                continue
        fi
        while IFS=$'\t' read -r number rule cls principle; do
                [[ -n $rule ]] || continue
                count=$((count + 1))
                ((count <= 30)) && hits+="${file}:${number}: $rule ($cls; $principle)"$'\n'
        done <<<"$out"
done
((count > 30)) && hits+="... and $((count - 30)) more hits"$'\n'

unread=()
for file in "${files[@]}"; do
        [[ $file == *.md ]] || continue
        if ! $have_transcript; then
                unread+=("$file")
                continue
        fi
        rel=${file#"$root"/}
        m=$(mtime "$file")
        read_count=$(jq -rn --arg abs "$file" --arg rel "$rel" --argjson m "$m" '[inputs
                | select(.type == "assistant")
                | . as $e
                | ($e.message.content // [])[]?
                | select(.type == "tool_use" and (.name == "Agent" or .name == "Task"))
                | select(((.input.prompt // "") | contains($abs) or contains($rel))
                        and (($e.timestamp | sub("\\.[0-9]+"; "") | fromdateiso8601) >= $m))] | length' "$transcript" 2>/dev/null) ||
                done_quiet 'cannot search the transcript for a cold read'
        [[ $read_count -gt 0 ]] || unread+=("$file")
done

lint_text=''
[[ -z $hits ]] || lint_text="prose-lint hits in documents changed this turn (fix each, or say in your report why a hit is a false match):
$hits"

if [[ ${#unread[@]} -gt 0 ]]; then
        marker_dir="${XDG_STATE_HOME:-$HOME/.local/state}/agent-hooks/prose-stop"
        marker="$marker_dir/$session"
        if [[ ! -e $marker ]]; then
                mkdir -p "$marker_dir" 2>/dev/null && : >"$marker" 2>/dev/null || done_quiet "cannot write $marker"
                list=$(printf '%s\n' "${unread[@]}")
                reason="These documents were written this turn and no Agent call after the last write names their path, so none has had a cold read:
$list
Give each path to a subagent that has not seen this conversation and ask it to judge the document against its reader and purpose, then fix what it finds. This hook stops the turn once per session.
$lint_text"
                jq -nc --arg reason "$reason" '{decision: "block", reason: $reason}'
                exit 0
        fi
fi

[[ -n $lint_text ]] || exit 0
jq -nc --arg ctx "$lint_text" '{hookSpecificOutput: {hookEventName: "Stop", additionalContext: $ctx}}'
exit 0
