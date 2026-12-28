#!/usr/bin/env bash
# Fixture suite for the PreToolUse Bash guards: block-destructive-git.sh and the Bash rules of
# rules.toml (run through guard-and-guide). Each line of cases.jsonl is one case:
#   id      unique name
#   hook    "git" (block-destructive-git.sh, default) or "guard" (guard-and-guide with rules.toml)
#   mode    "claude", "codex" (no mode argument), or "both" (default); guard cases run once
#   cwd     event cwd: "plain" (default, not a repository), "tmp" (the parent of every fixture),
#           "repo" (default jj workspace), "ws" (a second workspace), "wssub" (a directory in it), or
#           "renamed" (a primary checkout whose workspace is no longer named default); a third
#           workspace, ws2, has its working copy on top of the feature bookmark
#   cmd     the Bash command; {TMP}, {PLAIN}, {REPO}, and {WS} expand to the fixture paths
#   expect  "allow" (exit 0), "block" (exit 2, also with the ALLOW_DESTRUCTIVE_GIT=1 prefix), or
#           "override" (exit 2 as written, exit 0 with the prefix; override_cmd replaces the
#           prefixed form when a plain prefix would not reach the command)
#   stderr  optional substring the blocking message must contain
#   race    optional shell commands that run in the repo fixture, with the real jj, when the push scan
#           first starts gitleaks, as if another workspace used jj during the scan
#   churn   optional count: after each of the hook's first <churn> reads of the latest operation,
#           an unrelated jj operation runs
#   policy  optional tag of the policy change that set this expectation
#   why     one-line reason
# The repo fixture returns to its previous operation after every race or churn run.
# Lines starting with # and blank lines are ignored. Push cases build a throwaway jj repository
# with GitHub-shaped remote URLs; nothing is pushed and no network is used.
#
# Environment: HOOK_SCRIPT, RULES_FILE, CASES_FILE (defaults: next to this file), GUARD_BIN
# (guard-and-guide; required when guard cases exist), GITLEAKS_BIN (default: gitleaks on PATH),
# JOBS (default 1): split the cases into this many runs, each with its own fixtures, at the same time.

set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
hook=${HOOK_SCRIPT:-$here/../block-destructive-git.sh}
evaluator_hook=${EVALUATOR_HOOK:-$here/../guard-evaluator.sh}
rules=${RULES_FILE:-$here/../rules.toml}
cases=${CASES_FILE:-$here/cases.jsonl}
guard=${GUARD_BIN:-}

for tool in jq perl python3 jj git; do
        command -v "$tool" >/dev/null || {
                echo "run.sh: $tool is not on PATH" >&2
                exit 1
        }
done
if [[ -z ${GITLEAKS_BIN:-} ]]; then
        GITLEAKS_BIN=$(command -v gitleaks) || {
                echo 'run.sh: gitleaks is not on PATH' >&2
                exit 1
        }
fi
export GITLEAKS_BIN
[[ -f $hook && -f $rules && -f $cases ]] || {
        echo "run.sh: missing hook, rules, or cases file" >&2
        exit 1
}

tmp=$(mktemp -d "${TMPDIR:-/tmp}/ai-hooks-test.XXXXXX")
trap 'rm -rf "$tmp"' EXIT
tmp=$(cd "$tmp" && pwd -P)

jobs=${JOBS:-1}
[[ $jobs =~ ^[1-9][0-9]*$ ]] || {
        echo "run.sh: JOBS must be a positive integer: $jobs" >&2
        exit 1
}
if ((jobs > 1)); then
        awk -v jobs="$jobs" -v dir="$tmp" '!/^#/ && NF { print > (dir "/cases." (n++ % jobs)) }' "$cases"
        want=$(awk '!/^#/ && NF { n++ } END { print n + 0 }' "$cases")
        pids=()
        for shard in "$tmp"/cases.*; do
                JOBS=1 CASES_FILE=$shard "$BASH" "$here/run.sh" >"$shard.out" 2>&1 &
                pids+=("$!")
        done
        bad=0
        for pid in "${pids[@]}"; do wait "$pid" || bad=1; done
        cat "$tmp"/cases.*.out
        got=$(awk -F'[:,]' '/^cases: / { n += $2 } END { print n + 0 }' "$tmp"/cases.*.out)
        echo "total cases: $got of $want in ${#pids[@]} runs"
        [[ $bad -eq 0 && $got -eq $want && $want -gt 0 ]]
        exit
fi

# Isolate jj and git from the caller's configuration.
export HOME=$tmp/home
export XDG_CONFIG_HOME=$HOME/.config
export JJ_CONFIG=$tmp/jj-config.toml
export GIT_CONFIG_NOSYSTEM=1
export GIT_CONFIG_GLOBAL=$tmp/gitconfig
export AGENT_TRUSTED_GITHUB_OWNERS='trusted-org second-org'
mkdir -p "$HOME"
: >"$GIT_CONFIG_GLOBAL"
cat >"$JJ_CONFIG" <<'EOF'
[user]
name = "Hook Test"
email = "agent@example.org"

[revset-aliases]
"immutable_heads()" = "builtin_immutable_heads() | present(imm)"

[ui]
paginate = "never"
EOF

plain=$tmp/plain
repo=$tmp/repo
ws=$tmp/ws1
renamed=$tmp/renamed
mkdir -p "$plain"

j() {
        jj --no-pager --color=never "$@" >/dev/null 2>"$tmp/setup.err" || {
                cat "$tmp/setup.err" >&2
                echo "run.sh: fixture setup failed: jj $*" >&2
                exit 1
        }
}

# mk <bookmark> <content> [jj global options]: a commit on top of imm holding <bookmark>.txt.
mk() {
        local name=$1 content=$2
        shift 2
        j "$@" new imm -m "$name"
        printf '%s\n' "$content" >"$name.txt"
        j bookmark create "$name" -r @
}

j git init --no-colocate "$repo"
cd "$repo"
printf 'base\n' >base.txt
j commit -m base
j bookmark create imm -r @-
mk feature feature
mk main main
mk master master
mk develop develop
mk mine1 mine
mk other1 other --config user.email=other@example.org --config user.name=Other
# Assembled at run time so the repository's own secret scan does not flag this file.
fake_token=ghp_$(printf '%s' Zq7Rk2Lm9Px4Tw8Vb3Nc6Hd1Fg5Js0Qa7Ye2Ux | cut -c1-36)
mk leak "token = \"$fake_token\""
j new imm
j workspace add --name ws1 "$ws"
mkdir -p "$ws/sub"
# A workspace whose working copy is a child of feature, so editing feature would rebase it.
j workspace add --name ws2 -r feature "$tmp/ws2"

j git remote add origin https://github.com/example-org/repo.git
j git remote add trusted https://github.com/trusted-org/repo.git
j git remote add trustedssh git@github.com:Trusted-Org/repo.git
j git remote add trustedsshurl ssh://git@github.com/second-org/repo
j git remote add headdev https://github.com/example-org/other.git
j git remote add lookalike https://github.com.example.net/trusted-org/repo.git
j git remote add pushurl https://github.com/trusted-org/repo.git --push-url https://github.com/example-org/repo.git
j git remote add local "$tmp/remote.git"
gitdir=$(jj --no-pager git root)
# The remote's default branch, as `git clone` or `git remote set-head` records it.
git --git-dir="$gitdir" symbolic-ref refs/remotes/headdev/HEAD refs/remotes/headdev/develop

# A primary checkout whose workspace was renamed away from `default`.
j git init --no-colocate "$renamed"
cd "$renamed"
printf 'base\n' >base.txt
j commit -m base
j bookmark create imm -r @-
mk feature feature
j new imm
j workspace rename main-checkout
cd "$tmp"

# Stand-ins that advance the operation log while the hook runs, then hand over to the real tool.
# Each names its own committer: jj refuses a commit equal to one made in the same second.
real_jj=$(command -v jj)
real_gitleaks=$(command -v "$GITLEAKS_BIN")
shims=$tmp/shims
mkdir -p "$shims"
cat >"$shims/gitleaks" <<EOF
#!$BASH
if [[ -f "$tmp/race" ]]; then
        mv "$tmp/race" "$tmp/race.ran"
        (cd "$repo" && JJ_USER="Race \$\$" "$BASH" -euo pipefail "$tmp/race.ran") >"$tmp/race.log" 2>&1 || touch "$tmp/race.failed"
fi
exec "$real_gitleaks" "\$@"
EOF
cat >"$shims/jj" <<EOF
#!$BASH
status=0
"$real_jj" "\$@" || status=\$?
left=\$(<"$tmp/churn")
if [[ " \$* " == *" op log "* && \$left -gt 0 ]]; then
        echo \$((left - 1)) >"$tmp/churn"
        JJ_USER="Race \$\$" "$real_jj" -R "$repo" --ignore-working-copy new --no-edit imm -m churn >"$tmp/race.log" 2>&1 ||
                touch "$tmp/race.failed"
fi
exit \$status
EOF
chmod +x "$shims/gitleaks" "$shims/jj"

latest_operation() {
        jj -R "$repo" --ignore-working-copy op log --limit 1 --no-graph -T id
}

total_cases=0
runs=0
failed=0

# run_raced <mode> <cwd> <event>: run the git hook while the operation log of the repo fixture moves.
run_raced() {
        local mode=$1 dir=$2 event=$3 before path=$PATH args=()
        [[ $mode == claude ]] && args=(claude)
        before=$(latest_operation)
        rm -f "$tmp/race" "$tmp/race.ran" "$tmp/race.failed" "$tmp/race.log"
        echo "$churn" >"$tmp/churn"
        [[ -z $race ]] || printf '%s\n' "$race" >"$tmp/race"
        [[ $churn -eq 0 ]] || path=$shims:$PATH
        (cd "$dir" && printf '%s' "$event" |
                PATH=$path GITLEAKS_BIN=$shims/gitleaks bash "$hook" ${args[@]+"${args[@]}"}) \
                >"$tmp/out" 2>"$tmp/err" || status=$?
        if [[ -f $tmp/race || -f $tmp/race.failed || $(latest_operation) == "$before" ]]; then
                cat "$tmp/race.log" "$tmp/err" >&2 || true
                echo "run.sh: the operation log did not move as case $id asks" >&2
                exit 1
        fi
        j -R "$repo" --ignore-working-copy op restore "$before"
}

# run_one <hook> <mode> <cwd> <command> -> sets status, out, err
run_one() {
        local kind=$1 mode=$2 dir=$3 command=$4 event
        if [[ -n ${event_raw:-} ]]; then
                event=$event_raw
        else
                event=$(jq -nc --arg c "$command" --arg d "$dir" --arg t "${event_tool:-Bash}" --arg f "${event_field:-file_path}" '{tool_name: $t, tool_input: (if $t == "Bash" then {command: $c} else {($f): $c} end), cwd: $d}')
        fi
        status=0
        if [[ $kind == guard ]]; then
                (cd "$dir" && printf '%s' "$event" | "$guard" --config "$rules") >"$tmp/out" 2>"$tmp/err" || status=$?
                if [[ $status -eq 0 ]] && grep -q '"permissionDecision":"deny"' "$tmp/out"; then
                        status=2
                fi
        elif [[ $kind == evaluator ]]; then
                (cd "$dir" && printf '%s' "$event" | bash "$evaluator_hook") >"$tmp/out" 2>"$tmp/err" || status=$?
        elif [[ -n $race || $churn -gt 0 ]]; then
                run_raced "$mode" "$dir" "$event"
        elif [[ $mode == claude ]]; then
                (cd "$dir" && printf '%s' "$event" | bash "$hook" claude) >"$tmp/out" 2>"$tmp/err" || status=$?
        else
                (cd "$dir" && printf '%s' "$event" | bash "$hook") >"$tmp/out" 2>"$tmp/err" || status=$?
        fi
        runs=$((runs + 1))
}

outcome() {
        case $1 in
        0) echo allow ;;
        2) echo block ;;
        *) echo "error($1)" ;;
        esac
}

fail() {
        failed=$((failed + 1))
        printf 'FAIL %s [%s] %s\n  command: %s\n  stderr: %s\n' "$1" "$2" "$3" "$4" "$(head -c 400 "$tmp/err" | tr '\n' ' ')"
}

expand() {
        local s=$1
        s=${s//\{TMP\}/$tmp}
        s=${s//\{PLAIN\}/$plain}
        s=${s//\{REPO\}/$repo}
        s=${s//\{WS\}/$ws}
        printf '%s' "$s"
}

while IFS= read -r line; do
        [[ $line =~ ^[[:space:]]*(#|$) ]] && continue
        fields=$(printf '%s' "$line" | jq -er '
                if (.id | type) == "string" and (.cmd | type) == "string"
                        and (.expect | IN("allow", "block", "override"))
                        and ((.hook // "git") | IN("git", "guard", "evaluator"))
                        and ((.mode // "both") | IN("claude", "codex", "both"))
                        and ((.cwd // "plain") | IN("plain", "tmp", "repo", "ws", "wssub", "renamed"))
                        and ((.race // "") | type) == "string"
                        and ((.churn // 0) | type) == "number"
                        and (.why | type) == "string"
                then [.id, (.hook // "git"), (.mode // "both"), (.cwd // "plain"), .expect, .cmd,
                        (.override_cmd // ""), (.stderr // ""), (.tool // "Bash"), (.field // "file_path"),
                        (.raw_event // ""), (.race // ""), (.churn // 0)] | @json
                else error("invalid case") end') || {
                echo "run.sh: invalid case line: $line" >&2
                exit 1
        }
        id=$(jq -r '.[0]' <<<"$fields")
        kind=$(jq -r '.[1]' <<<"$fields")
        modes=$(jq -r '.[2]' <<<"$fields")
        where=$(jq -r '.[3]' <<<"$fields")
        expect=$(jq -r '.[4]' <<<"$fields")
        cmd=$(expand "$(jq -r '.[5]' <<<"$fields")")
        override_cmd=$(expand "$(jq -r '.[6]' <<<"$fields")")
        want_err=$(jq -r '.[7]' <<<"$fields")
        event_tool=$(jq -r '.[8]' <<<"$fields")
        event_field=$(jq -r '.[9]' <<<"$fields")
        event_raw=$(jq -r '.[10]' <<<"$fields")
        race=$(expand "$(jq -r '.[11]' <<<"$fields")")
        churn=$(jq -r '.[12]' <<<"$fields")
        if [[ -z $override_cmd ]]; then
                if [[ $kind == evaluator ]]; then override_cmd="ALLOW_EVALUATOR_EDIT=1 $cmd"; else override_cmd="ALLOW_DESTRUCTIVE_GIT=1 $cmd"; fi
        fi
        case $where in
        plain) dir=$plain ;;
        tmp) dir=$tmp ;;
        repo) dir=$repo ;;
        ws) dir=$ws ;;
        wssub) dir=$ws/sub ;;
        renamed) dir=$renamed ;;
        esac
        if [[ $kind == guard ]]; then
                [[ -n $guard ]] || {
                        echo "run.sh: case $id needs GUARD_BIN" >&2
                        exit 1
                }
                modes=guard
        elif [[ $modes == both ]]; then
                modes='claude codex'
        fi
        total_cases=$((total_cases + 1))
        for mode in $modes; do
                run_one "$kind" "$mode" "$dir" "$cmd"
                got=$(outcome "$status")
                want=$([[ $expect == allow ]] && echo allow || echo block)
                if [[ $got != "$want" ]]; then
                        fail "$id" "$mode" "expected $want, got $got" "$cmd"
                        continue
                fi
                if [[ -n $want_err ]] && ! grep -qF -- "$want_err" "$tmp/err"; then
                        fail "$id" "$mode" "stderr lacks: $want_err" "$cmd"
                        continue
                fi
                [[ $expect == allow || $kind == guard || $event_tool != Bash ]] && continue
                run_one "$kind" "$mode" "$dir" "$override_cmd"
                got=$(outcome "$status")
                want=$([[ $expect == override ]] && echo allow || echo block)
                if [[ $got != "$want" ]]; then
                        fail "$id" "$mode" "with override prefix: expected $want, got $got" "$override_cmd"
                fi
        done
done <"$cases"

echo "cases: $total_cases, hook runs: $runs, failed: $failed"
if [[ $total_cases -eq 0 || $runs -eq 0 ]]; then
        echo 'run.sh: no cases ran' >&2
        exit 1
fi
[[ $failed -eq 0 ]]
