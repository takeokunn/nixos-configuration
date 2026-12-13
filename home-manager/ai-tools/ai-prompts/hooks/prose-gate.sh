#!/bin/bash
# PreToolUse hook for Bash, shared by Claude Code and Codex: runs prose-lint over the text that
# `gh pr create`, `gh pr edit`, `gh issue create`, `gh pr comment`, and `gh issue comment` publish
# (--body, -b, --body-file, -F) and denies the command once per session when a deny rule hits.
#
# Only the rules in deny_rules may deny. A labelled sample of real hits put exactly these three at a precision of
# 0.8 or more; every other prose-lint hit is a warning and does not stop the command. The class column
# prose-lint prints is not used for this, because it still carries the pre-measurement classes.
#
# The linted text is the argument of each --body or -b (double-quoted, single-quoted, bare, or a
# `"$(cat <<'EOF' ... EOF)"` heredoc) and the content of each --body-file or -F that exists; the title
# and other arguments are not linted. An argument the hook cannot read without running the shell (a
# variable, another command substitution) is skipped with a note on stderr, as is a body file that
# does not exist yet; the command then runs on what could be read.
#
# The deny is issued at most once per session, recorded by a marker file, so a false match costs one
# retry instead of a loop. Any failure of the hook itself (unreadable input, prose-lint missing or
# failing) is written to stderr and lets the command run.

set -uo pipefail

deny_rules='ja-deixis ja-tsubusu ja-kiku'

pass() {
        echo "prose-gate: $*" >&2
        exit 0
}

IFS= read -r -d '' input
cmd=$(printf '%s' "$input" | jq -r '.tool_input.command | strings' 2>/dev/null) || pass 'unreadable hook input; command allowed'
[[ -n $cmd ]] || exit 0

publishes=$(printf '%s' "$cmd" | jq -Rsr '
        if test("\\bgh\\b[^;&|\\n]*?\\b(pr\\s+(create|edit|comment)|issue\\s+(create|comment))\\b")
                and test("(^|\\s)(--body|--body-file|-b|-F)(\\s|=)")
        then "yes" else "no" end' 2>/dev/null) || pass 'cannot inspect the command; command allowed'
[[ $publishes == yes ]] || exit 0

fields=$(printf '%s' "$input" | jq -r '[(.session_id // "" | tostring), (.cwd // "" | tostring)] | join("\u001f")' 2>/dev/null) ||
        pass 'unreadable hook input; command allowed'
IFS=$'\x1f' read -r session cwd <<<"$fields"
session=${session//[^A-Za-z0-9_-]/}
[[ -n $session ]] || exit 0

marker_dir="${XDG_STATE_HOME:-$HOME/.local/state}/agent-hooks/prose-gate"
marker="$marker_dir/$session"
[[ -e $marker ]] && exit 0

# lint_source <label> <file or -> [text]: prints "<label> line N: rule (principle)" for each deny hit;
# with `-` the text argument is linted instead of a file.
lint_source() {
        local label=$1 source=$2 out rc=0
        if [[ $source == - ]]; then
                out=$(printf '%s\n' "$3" | prose-lint -) || rc=$?
        else
                out=$(prose-lint "$source") || rc=$?
        fi
        if [[ $rc -gt 1 ]]; then
                echo "prose-gate: prose-lint failed with status $rc on $label; command allowed" >&2
                return 1
        fi
        local rule principle number
        while IFS=$'\t' read -r number rule _ principle; do
                [[ -n $rule && " $deny_rules " == *" $rule "* ]] || continue
                printf '%s line %s: %s (%s)\n' "$label" "$number" "$rule" "$principle"
        done <<<"$out"
}

# Each match is one --body/-b argument: the heredoc body, double-quoted, single-quoted, or bare text;
# null when the argument starts with `$` and cannot be read statically.
bodies=$(printf '%s' "$cmd" | jq -Rsc '
        [match("(?:^|\\s)(?:--body|-b)(?:\\s+|=)(?:\"\\$\\(cat <<-?\\\\?[\u0027\"]?(\\w+)[\u0027\"]?\\n((?s:.*?))\\n[ \\t]*\\1(?:\\n|$)|\"((?:[^\"\\\\]|\\\\.)*)\"|\u0027([^\u0027]*)\u0027|([^\\s\"\u0027;&|$][^\\s;&|]*)|(\\$[^\\s;&|]*))"; "g")
         | .captures | map(.string) | .[1] // .[2] // .[3] // .[4]]' 2>/dev/null) ||
        pass 'cannot read the --body arguments; command allowed'
hits=''
while IFS= read -r item; do
        [[ -n $item ]] || continue
        if [[ $item == null ]]; then
                echo 'prose-gate: a --body argument is built by the shell and was not checked' >&2
                continue
        fi
        text=$(printf '%s' "$item" | jq -r .)
        more=$(lint_source 'body' - "$text") || exit 0
        [[ -z $more ]] || hits+=${hits:+$'\n'}$more
done < <(printf '%s' "$bodies" | jq -c '.[]')

body_files=$(printf '%s' "$cmd" | jq -Rsr '
        [match("(?:--body-file|(?<![A-Za-z-])-F)[ =]+(?:\"([^\"]+)\"|\u0027([^\u0027]+)\u0027|([^ \"\u0027;&|]+))"; "g")
         | .captures | map(.string | select(. != null)) | .[0]] | .[]' 2>/dev/null) ||
        pass 'cannot read the --body-file arguments; command allowed'
while IFS= read -r file; do
        [[ -n $file && $file != - ]] || continue
        [[ $file == /* ]] || file="${cwd:-.}/$file"
        [[ -f $file ]] || continue
        more=$(lint_source "$file" "$file") || exit 0
        [[ -z $more ]] || hits+=${hits:+$'\n'}$more
done <<<"$body_files"

[[ -n $hits ]] || exit 0

mkdir -p "$marker_dir" 2>/dev/null && : >"$marker" 2>/dev/null || pass "cannot write $marker; command allowed"

reason="prose-lint found text that the writing principles rule out in what this command publishes:
$hits
Rewrite those lines, then run the command again. If a hit is a false match, say why in your report and run the command again unchanged. This hook stops such a command once per session."
jq -nc --arg reason "$reason" \
        '{hookSpecificOutput: {hookEventName: "PreToolUse", permissionDecision: "deny", permissionDecisionReason: $reason}}'
exit 0
