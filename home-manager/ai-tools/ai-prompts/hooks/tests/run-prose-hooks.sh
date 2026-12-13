#!/usr/bin/env bash
# Fixture suite for prose-gate.sh, prose-stop.sh, and require-pr-screenshot.sh.
#   run-prose-hooks.sh gate|stop|shot
# runs the cases of one hook: prose-gate-cases.jsonl, prose-stop-cases.jsonl, or
# require-pr-screenshot-cases.jsonl next to this file. Each line is one case:
#   id          unique name; also the session id, so each case starts without a deny marker
#   why         one-line reason
#   files       {path: content | {content, at}} written into the case's fixture repository; `at` is
#               "before" or "after" (default) the turn start of the transcript
#   develop     (shot) paths committed on a develop branch (and origin/develop) before the feature branch
#   changed     (shot) paths committed on a feature branch on top of origin/main, or of develop
#   gh_merge_base  (shot) the feature branch's branch.<name>.gh-merge-base setting
#   transcript  JSON lines of the Claude Code transcript; a string "@+N" or "@-N" becomes the turn
#               start (2026-01-01T00:00:00Z) plus or minus N seconds; {DIR} is the fixture path
#   vcs         "git" (default) or "jj" (a jj workspace without a git work tree; needs jj on PATH)
#   lint        "real" (default) or "broken" (a prose-lint that exits 3)
#   scratch     PROSE_STOP_SCRATCH_DIRS for the case (default: a directory that holds no fixture)
#   steps       the hook runs, in order: {event, expect, contains, stderr}. `event` is the hook input
#               with cwd, session_id, and (stop) transcript_path filled in when absent; {DIR} expands.
#               `expect` is the output kind: none (empty stdout), deny (PreToolUse deny), block
#               (Stop decision block), or context (Stop additionalContext). Every run must exit 0.
#               `contains` and `stderr` are substrings the stdout or stderr must hold; `lacks` one
#               the stdout must not.
# Lines starting with # and blank lines are ignored.
#
# Environment: PROSE_LINT_BIN (default: prose-lint on PATH) and HOOKS_DIR (default: the parent of this
# directory).

set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
hooks_dir=${HOOKS_DIR:-$here/..}
kind=${1:-}
case $kind in
gate) hook=$hooks_dir/prose-gate.sh cases=$here/prose-gate-cases.jsonl ;;
stop) hook=$hooks_dir/prose-stop.sh cases=$here/prose-stop-cases.jsonl ;;
shot) hook=$hooks_dir/require-pr-screenshot.sh cases=$here/require-pr-screenshot-cases.jsonl ;;
*)
        echo 'usage: run-prose-hooks.sh gate|stop|shot' >&2
        exit 1
        ;;
esac
lint=${PROSE_LINT_BIN:-$(command -v prose-lint || true)}
for tool in jq git perl jj; do
        command -v "$tool" >/dev/null || {
                echo "run-prose-hooks.sh: $tool is not on PATH" >&2
                exit 1
        }
done
[[ -x $lint && -f $hook && -f $cases ]] || {
        echo 'run-prose-hooks.sh: missing prose-lint, hook, or cases file' >&2
        exit 1
}

tmp=$(mktemp -d "${TMPDIR:-/tmp}/prose-hooks-test.XXXXXX")
trap 'rm -rf "$tmp"' EXIT
tmp=$(cd "$tmp" && pwd -P)

export HOME=$tmp/home
unset XDG_STATE_HOME
export JJ_CONFIG=$tmp/jj-config.toml
printf '[user]\nname = "Hook Test"\nemail = "agent@example.org"\n\n[ui]\npaginate = "never"\n' >"$JJ_CONFIG"
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=$tmp/gitconfig
printf '[user]\n\tname = Hook Test\n\temail = agent@example.org\n' >"$GIT_CONFIG_GLOBAL"
mkdir -p "$HOME" "$tmp/bin-real" "$tmp/bin-broken" "$tmp/scratch"
ln -s "$lint" "$tmp/bin-real/prose-lint"
printf '#!/bin/sh\nexit 3\n' >"$tmp/bin-broken/prose-lint"
chmod +x "$tmp/bin-broken/prose-lint"

t0=1767225600
total=0
runs=0
failed=0

fail() {
        failed=$((failed + 1))
        printf 'FAIL %s step %s: %s\n  stdout: %s\n  stderr: %s\n' "$1" "$2" "$3" \
                "$(head -c 300 "$tmp/out" | tr '\n' ' ')" "$(head -c 300 "$tmp/err" | tr '\n' ' ')"
}

classify() {
        if [[ ! -s $tmp/out ]]; then
                echo none
        elif jq -e '.hookSpecificOutput.permissionDecision == "deny"' "$tmp/out" >/dev/null 2>&1; then
                echo deny
        elif jq -e '.decision == "block"' "$tmp/out" >/dev/null 2>&1; then
                echo block
        elif jq -e '.hookSpecificOutput.additionalContext | strings' "$tmp/out" >/dev/null 2>&1; then
                echo context
        else
                echo unrecognised
        fi
}

while IFS= read -r line; do
        [[ $line =~ ^[[:space:]]*(#|$) ]] && continue
        jq -e '(.id | type) == "string" and (.why | type) == "string" and (.steps | type) == "array" and (.steps | length) > 0
                and all(.steps[]; (.event | type) == "object" and (.expect | IN("none", "deny", "block", "context")))' \
                <<<"$line" >/dev/null || {
                        echo "run-prose-hooks.sh: invalid case line: $line" >&2
                        exit 1
                }
        id=$(jq -r .id <<<"$line")
        dir=$tmp/work/$id
        mkdir -p "$dir"
        if [[ $(jq -r '.vcs // "git"' <<<"$line") == jj ]]; then
                jj --no-pager --color=never git init --no-colocate "$dir" >/dev/null 2>"$tmp/setup.err" || {
                        cat "$tmp/setup.err" >&2
                        exit 1
                }
        else
                git -C "$dir" init -q -b main
                git -C "$dir" commit -q --allow-empty -m base
                git -C "$dir" update-ref refs/remotes/origin/main HEAD
                git -C "$dir" symbolic-ref refs/remotes/origin/HEAD refs/remotes/origin/main
        fi

        develop=$(jq -r '.develop // [] | .[]' <<<"$line")
        if [[ -n $develop ]]; then
                git -C "$dir" checkout -q -b develop
                while IFS= read -r path; do
                        mkdir -p "$dir/$(dirname "$path")"
                        printf 'x\n' >"$dir/$path"
                done <<<"$develop"
                git -C "$dir" add -A
                git -C "$dir" commit -q -m develop
                git -C "$dir" update-ref refs/remotes/origin/develop HEAD
        fi
        changed=$(jq -r '.changed // [] | .[]' <<<"$line")
        if [[ -n $changed ]]; then
                git -C "$dir" checkout -q -b feature
                while IFS= read -r path; do
                        mkdir -p "$dir/$(dirname "$path")"
                        printf 'x\n' >"$dir/$path"
                done <<<"$changed"
                git -C "$dir" add -A
                git -C "$dir" commit -q -m feature
                merge_base=$(jq -r '.gh_merge_base // empty' <<<"$line")
                [[ -z $merge_base ]] || git -C "$dir" config branch.feature.gh-merge-base "$merge_base"
        fi

        while IFS=$'\t' read -r path at; do
                [[ -n $path ]] || continue
                mkdir -p "$dir/$(dirname "$path")"
                jq -r --arg p "$path" '.files[$p] | if type == "string" then . else .content end' <<<"$line" >"$dir/$path"
                case $at in before) stamp=$((t0 - 100)) ;; *) stamp=$((t0 + 50)) ;; esac
                perl -e 'utime $ARGV[0], $ARGV[0], $ARGV[1]' "$stamp" "$dir/$path"
        done < <(jq -r '.files // {} | to_entries[] | [.key, (.value | if type == "object" then .at // "after" else "after" end)] | @tsv' <<<"$line")

        # The shot hook reads committed history, so the jj fixture's files are committed.
        if [[ $kind == shot && $(jq -r '.vcs // "git"' <<<"$line") == jj ]]; then
                (cd "$dir" && jj --no-pager --color=never commit -m fixture >/dev/null 2>&1)
        fi

        transcript=$tmp/work/$id.jsonl
        jq -c --argjson t0 "$t0" --arg dir "$dir" '.transcript // [] | .[]
                | walk(if type == "string" then
                        (if test("^@[+-][0-9]+$") then ($t0 + (.[1:] | tonumber)) | todate else gsub("\\{DIR\\}"; $dir) end)
                else . end)' <<<"$line" >"$transcript"

        scratch=$(jq -r --arg dir "$dir" --arg d "$tmp/scratch" '.scratch // $d | gsub("\\{DIR\\}"; $dir)' <<<"$line")
        case $(jq -r '.lint // "real"' <<<"$line") in
        broken) path_prefix=$tmp/bin-broken ;;
        *) path_prefix=$tmp/bin-real ;;
        esac

        total=$((total + 1))
        step=0
        while IFS= read -r stepjson; do
                step=$((step + 1))
                event=$(jq -c --arg dir "$dir" --arg id "$id" --arg tr "$transcript" --arg kind "$kind" '.event
                        | walk(if type == "string" then gsub("\\{DIR\\}"; $dir) else . end)
                        | .cwd //= $dir | .session_id //= $id
                        | if $kind == "stop" then .transcript_path //= $tr else . end' <<<"$stepjson")
                status=0
                (cd "$dir" && printf '%s' "$event" |
                        PATH=$path_prefix:$PATH PROSE_STOP_SCRATCH_DIRS=$scratch bash "$hook") >"$tmp/out" 2>"$tmp/err" || status=$?
                runs=$((runs + 1))
                if [[ $status -ne 0 ]]; then
                        fail "$id" "$step" "exit status $status"
                        continue
                fi
                want=$(jq -r .expect <<<"$stepjson")
                got=$(classify)
                if [[ $got != "$want" ]]; then
                        fail "$id" "$step" "expected $want, got $got"
                        continue
                fi
                contains=$(jq -r '.contains // empty' <<<"$stepjson")
                if [[ -n $contains ]] && ! jq -r '.. | strings' "$tmp/out" | grep -qF -- "$contains"; then
                        fail "$id" "$step" "stdout lacks: $contains"
                        continue
                fi
                lacks=$(jq -r '.lacks // empty' <<<"$stepjson")
                if [[ -n $lacks ]] && jq -r '.. | strings' "$tmp/out" | grep -qF -- "$lacks"; then
                        fail "$id" "$step" "stdout holds: $lacks"
                        continue
                fi
                want_err=$(jq -r '.stderr // empty' <<<"$stepjson")
                if [[ -n $want_err ]] && ! grep -qF -- "$want_err" "$tmp/err"; then
                        fail "$id" "$step" "stderr lacks: $want_err"
                fi
        done < <(jq -c '.steps[]' <<<"$line")
done <"$cases"

echo "$kind cases: $total, hook runs: $runs, failed: $failed"
if [[ $total -eq 0 || $runs -eq 0 ]]; then
        echo 'run-prose-hooks.sh: no cases ran' >&2
        exit 1
fi
[[ $failed -eq 0 ]]
