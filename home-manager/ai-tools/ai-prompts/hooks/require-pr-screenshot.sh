#!/bin/bash
# PreToolUse hook for Bash, shared by Claude Code and Codex: denies the first `gh pr create` in a
# session whose diff changes a screen file (.tsx, .jsx, .vue, .svelte, .css, .scss, .html) while the
# command carries no image: no --attach flag and no Markdown image or <img> tag in a --body or -b
# argument or in a --body-file that exists. The title is not read. A body argument built by the shell
# (a variable, another command substitution) cannot be read, so it is skipped with a note on stderr.
#
# The diff is the head against the base: --base, else the current branch's gh-merge-base setting
# (which `gh pr create` also prefers), else origin/HEAD; --head defaults to HEAD. A jj workspace with
# no git work tree uses trunk() and the working copy instead. The extension is
# only a proxy for "changes what the user sees", so a stylesheet change that alters nothing visible is
# also stopped once. The deny is issued at most once per session, recorded by a marker file. Any
# failure of the hook itself is written to stderr and lets the command run.

set -uo pipefail

pass() {
        echo "require-pr-screenshot: $*" >&2
        exit 0
}

IFS= read -r -d '' input
cmd=$(printf '%s' "$input" | jq -r '.tool_input.command | strings' 2>/dev/null) || pass 'unreadable hook input; command allowed'
[[ -n $cmd ]] || exit 0

printf '%s' "$cmd" | grep -Eq '\bgh\b[^;&|]*\bpr[[:space:]]+create\b' || exit 0
printf '%s' "$cmd" | grep -Eq '(^|[[:space:]])--attach([[:space:]=]|$)' && exit 0

fields=$(printf '%s' "$input" | jq -r '[(.session_id // "" | tostring), (.cwd // "" | tostring)] | join("\u001f")' 2>/dev/null) ||
        pass 'unreadable hook input; command allowed'
IFS=$'\x1f' read -r session cwd <<<"$fields"
session=${session//[^A-Za-z0-9_-]/}
[[ -n $session && -d $cwd ]] || exit 0

marker_dir="${XDG_STATE_HOME:-$HOME/.local/state}/agent-hooks/require-pr-screenshot"
marker="$marker_dir/$session"
[[ -e $marker ]] && exit 0

image_ref='!\[[^]]*\]\(|<img[[:space:]]'
# Each match is one --body/-b argument: the heredoc body, double-quoted, single-quoted, or bare text;
# null when the argument starts with `$` and cannot be read statically.
bodies=$(printf '%s' "$cmd" | jq -Rsc '
        [match("(?:^|\\s)(?:--body|-b)(?:\\s+|=)(?:\"\\$\\(cat <<-?\\\\?[\u0027\"]?(\\w+)[\u0027\"]?\\n((?s:.*?))\\n[ \\t]*\\1(?:\\n|$)|\"((?:[^\"\\\\]|\\\\.)*)\"|\u0027([^\u0027]*)\u0027|([^\\s\"\u0027;&|$][^\\s;&|]*)|(\\$[^\\s;&|]*))"; "g")
         | .captures | map(.string) | .[1] // .[2] // .[3] // .[4]]' 2>/dev/null) ||
        pass 'cannot read the --body arguments; command allowed'
while IFS= read -r item; do
        [[ -n $item ]] || continue
        if [[ $item == null ]]; then
                echo 'require-pr-screenshot: a --body argument is built by the shell and was not checked' >&2
                continue
        fi
        printf '%s' "$item" | jq -r . | grep -Eq "$image_ref" && exit 0
done < <(printf '%s' "$bodies" | jq -c '.[]')
body_files=$(printf '%s' "$cmd" | jq -Rsr '
        [match("(?:--body-file|(?<![A-Za-z-])-F)[ =]+(?:\"([^\"]+)\"|\u0027([^\u0027]+)\u0027|([^ \"\u0027;&|]+))"; "g")
         | .captures | map(.string | select(. != null)) | .[0]] | .[]' 2>/dev/null) ||
        pass 'cannot read the --body-file arguments; command allowed'
while IFS= read -r file; do
        [[ -n $file && $file != - ]] || continue
        [[ $file == /* ]] || file="$cwd/$file"
        [[ -f $file ]] && grep -Eq "$image_ref" "$file" && exit 0
done <<<"$body_files"

flag_value() {
        printf '%s' "$cmd" | jq -Rsr --arg long "$1" --arg short "$2" '
                [match("(?:^|\\s)(?:--" + $long + "|-" + $short + ")[ =]+(?:\"([^\"]+)\"|([^ \"\u0027;&|]+))"; "g")
                 | .captures | map(.string | select(. != null)) | .[0]] | last // empty' 2>/dev/null
}
base=$(flag_value base B) || pass 'cannot read --base; command allowed'
head=$(flag_value head H) || pass 'cannot read --head; command allowed'
head=${head#*:}

if root=$(git -C "$cwd" rev-parse --show-toplevel 2>/dev/null); then
        branch=${head:-$(git -C "$root" rev-parse --abbrev-ref HEAD 2>/dev/null)}
        configured=$(git -C "$root" config --get "branch.$branch.gh-merge-base" 2>/dev/null)
        base_ref=${base:+origin/$base}
        base_ref=${base_ref:-${configured:+origin/$configured}}
        files=$(git -C "$root" diff --name-only "${base_ref:-origin/HEAD}...${head:-HEAD}" 2>/dev/null) ||
                pass 'git diff failed; command allowed'
elif root=$(cd "$cwd" && jj --ignore-working-copy root 2>/dev/null); then
        jj_from=${base:+$base@origin}
        files=$(cd "$root" && jj --ignore-working-copy --no-pager --color=never diff --name-only \
                --from "${jj_from:-trunk()}" --to "${head:-@}" 2>/dev/null) ||
                pass 'jj diff failed; command allowed'
else
        exit 0
fi

screens=$(printf '%s\n' "$files" | grep -E '\.(tsx|jsx|vue|svelte|css|scss|html)$' | head -5) || exit 0
[[ -n $screens ]] || exit 0

mkdir -p "$marker_dir" 2>/dev/null && : >"$marker" 2>/dev/null || pass "cannot write $marker; command allowed"

reason="This pull request changes screen files and the command carries no image:
$screens
Take screenshots as the pull-request skill describes (pr-shot-box frames the changed area), attach them with --attach or reference them in the body, then run the command again. If the change alters nothing visible, say so in your report and run the command again unchanged. This hook stops such a command once per session."
jq -nc --arg reason "$reason" \
        '{hookSpecificOutput: {hookEventName: "PreToolUse", permissionDecision: "deny", permissionDecisionReason: $reason}}'
exit 0
