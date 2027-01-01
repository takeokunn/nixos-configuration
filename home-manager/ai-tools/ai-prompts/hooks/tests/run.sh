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
#   nshell  expectation in nshell mode, where it differs from expect
#   nshell_dir  where nshell runs in that mode, if not in cwd: a cwd name, or unknown for no record
# The repo fixture returns to its previous operation after every race or churn run.
# Lines starting with # and blank lines are ignored. Push cases build a throwaway jj repository
# with GitHub-shaped remote URLs; nothing is pushed and no network is used.
#
# Environment: HOOK_SCRIPT, RULES_FILE, CASES_FILE (defaults: next to this file), GUARD_BIN
# (guard-and-guide; required when guard cases exist), GITLEAKS_BIN (default: gitleaks on PATH),
# NSHELL_ADAPTER selects nshell mode: every Bash case is sent as an nshell `run` call with both tool
# names, through hooks/nshell-adapter.py at that path, or to the hook as it is when it is `none`.
# Each run records the directory nshell would run in as the proxy does, so a case gets the same
# verdict as in Bash. Cases with raw events, other tools, races, or churn are skipped.
#
# JOBS (default 1): run the cases in this many workers at the same time. Each worker is started as
# `--worker <claims> <fixtures>`: it copies the repositories in <fixtures> as its own and takes the next
# case that no other worker has taken, where creating <claims>/<case number> takes that case.

set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
hook=${HOOK_SCRIPT:-$here/../block-destructive-git.sh}
evaluator_hook=${EVALUATOR_HOOK:-$here/../guard-evaluator.sh}
rules=${RULES_FILE:-$here/../rules.toml}
cases=${CASES_FILE:-$here/cases.jsonl}
# The cases are read after this script has changed directory.
[[ $cases == /* ]] || cases=$PWD/$cases
guard=${GUARD_BIN:-}
claims='' template=''
nshell=${NSHELL_ADAPTER:-}
[[ -z $nshell || $nshell == none || $nshell == /* ]] || nshell=$PWD/$nshell
if [[ ${1:-} == --worker ]]; then claims=$2 template=$3; fi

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

build_fixtures() {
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
}

if [[ -n $template ]]; then
        cp -Rp "$template/plain" "$template/repo" "$template/renamed" "$template/ws1" "$template/ws2" "$tmp"
        # The copied git config still points `local` into the fixtures it was copied from.
        j -R "$repo" --ignore-working-copy git remote set-url local "$tmp/remote.git"
else
        build_fixtures
fi
cd "$tmp"

if ((jobs > 1)); then
        want=$(awk '!/^#/ && NF { n++ } END { print n + 0 }' "$cases")
        ((want > 0)) || {
                echo 'run.sh: no cases ran' >&2
                exit 1
        }
        mkdir "$tmp/claims"
        pids=()
        for ((n = 0; n < jobs && n < want; n++)); do
                JOBS=1 CASES_FILE=$cases "$BASH" "$here/run.sh" --worker "$tmp/claims" "$tmp" >"$tmp/worker.$n.out" 2>&1 &
                pids+=("$!")
        done
        bad=0
        for pid in "${pids[@]}"; do wait "$pid" || bad=1; done
        cat "$tmp"/worker.*.out
        got=$(awk -F'[:,]' '/^cases: / { n += $2 } END { print n + 0 }' "$tmp"/worker.*.out)
        echo "total cases: $got of $want in ${#pids[@]} runs"
        [[ $bad -eq 0 && $got -eq $want ]]
        exit
fi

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
skipped=0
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

# run_one <hook> <mode> <cwd> <event> -> sets status, out, err
run_one() {
        local kind=$1 mode=$2 dir=$3 event=$4 name args=() argv=() wrap=()
        status=0
        if [[ -n $nshell ]]; then
                name=mcp__nshell__run
                [[ $mode == claude ]] && name=mcp__plugin_hm_nshell__run && args=(claude)
                event=$(jq -c --arg name "$name" '.tool_name = $name | .tool_input = {input: .tool_input.command, lang: "sh"}' <<<"$event")
                case $kind in
                guard) argv=("$guard" --config "$rules") ;;
                evaluator) argv=(bash "$evaluator_hook") ;;
                *) argv=(bash "$hook" ${args[@]+"${args[@]}"}) ;;
                esac
                if [[ $nshell != none ]]; then
                        wrap=(python3 -I "$nshell" gate)
                        [[ $kind == git ]] && wrap+=(--nshell-cwd)
                        wrap+=(--)
                fi
                # What the proxy records, under this process: an ancestor of the adapter.
                local record=$HOME/.local/state/nshell-mcp-proxy/$BASHPID.$BASHPID
                if [[ -n $nshell_dir ]]; then
                        mkdir -p "${record%/*}"
                        printf '%s' "$nshell_dir" >"$record"
                fi
                (cd "$dir" && printf '%s' "$event" | ${wrap[@]+"${wrap[@]}"} "${argv[@]}") >"$tmp/out" 2>"$tmp/err" || status=$?
                rm -f "$record"
                if [[ $kind == guard && $status -eq 0 ]] && grep -q '"permissionDecision":"deny"' "$tmp/out"; then
                        status=2
                fi
        elif [[ $kind == guard ]]; then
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

# Every case is validated and turned into its hook events here, in one jq run. Each case is `width`
# NUL-terminated fields, in the order the loop below reads them.
width=16
jq -nR --raw-output0 --arg tmp "$tmp" --arg plain "$plain" --arg repo "$repo" --arg ws "$ws" --arg renamed "$renamed" '
        def chomp: until(endswith("\n") | not; .[:-1]);
        def expand: split("{TMP}") | join($tmp) | split("{PLAIN}") | join($plain)
                | split("{REPO}") | join($repo) | split("{WS}") | join($ws);
        def text: tostring | chomp;
        [inputs | select(test("^\\s*(#|$)") | not) | . as $line
        | try (fromjson
                | if (.id | type) == "string" and (.cmd | type) == "string"
                        and (.expect | IN("allow", "block", "override"))
                        and ((.hook // "git") | IN("git", "guard", "evaluator"))
                        and ((.mode // "both") | IN("claude", "codex", "both"))
                        and ((.cwd // "plain") | IN("plain", "tmp", "repo", "ws", "wssub", "renamed"))
                        and ((.nshell_dir // "unknown") | IN("unknown", "plain", "tmp", "repo", "ws"))
                        and ((.race // "") | type) == "string"
                        and ((.churn // 0) | type) == "number"
                        and (.why | type) == "string"
                then . else error("invalid case") end)
          catch error("invalid case line: " + $line)]
        # Raced and churn cases take the longest: sorted first, so that no worker starts one last.
        | sort_by((.race // "") == "" and (.churn // 0) == 0) | .[]
        | (.hook // "git") as $hook
        | (.tool // "Bash" | text) as $tool
        | (.field // "file_path" | text) as $field
        | (.raw_event // "" | text) as $raw
        | (.cmd | chomp | expand | chomp) as $cmd
        | (.override_cmd // "" | text | expand | chomp) as $given
        | (if $given != "" then $given
           elif $hook == "evaluator" then "ALLOW_EVALUATOR_EDIT=1 " + $cmd
           else "ALLOW_DESTRUCTIVE_GIT=1 " + $cmd end) as $override
        | {plain: $plain, tmp: $tmp, repo: $repo, ws: $ws, wssub: ($ws + "/sub"), renamed: $renamed} as $dirs
        | $dirs[.cwd // "plain"] as $dir
        | (if .nshell_dir == null then $dir elif .nshell_dir == "unknown" then "" else $dirs[.nshell_dir] end) as $runs_in
        | (if $tool == "" then "Bash" else $tool end) as $name
        | def event($c):
                if $raw != "" then $raw
                else {tool_name: $name,
                        tool_input: (if $name == "Bash" then {command: $c} else {(if $field == "" then "file_path" else $field end): $c} end),
                        cwd: $dir} | tojson
                end;
          (.id | chomp), $hook, (.mode // "both"), .expect, $cmd, $override, (.stderr // "" | text), $tool,
          (.race // "" | chomp | expand | chomp), (.churn // 0 | tostring), $dir, event($cmd), event($override),
          (if $raw == "" then "" else "raw" end), (.nshell // ""), $runs_in
' "$cases" >"$tmp/plan" || {
        echo "run.sh: cannot read the cases: $cases" >&2
        exit 1
}
mapfile -d '' -t plan <"$tmp/plan"

for ((at = 0; at < ${#plan[@]}; at += width)); do
        if [[ -n $claims ]]; then
                set -C
                if : 2>/dev/null >"$claims/$((at / width))"; then set +C; else
                        set +C
                        continue
                fi
        fi
        fields=("${plan[@]:at:width}")
        id=${fields[0]} kind=${fields[1]} modes=${fields[2]} expect=${fields[3]} cmd=${fields[4]}
        override_cmd=${fields[5]} want_err=${fields[6]} event_tool=${fields[7]} race=${fields[8]}
        churn=${fields[9]} dir=${fields[10]} event=${fields[11]} override_event=${fields[12]}
        raw=${fields[13]} nshell_expect=${fields[14]} nshell_dir=${fields[15]}
        if [[ -n $nshell ]]; then
                total_cases=$((total_cases + 1))
                if [[ -n $race || $churn -gt 0 || -n $raw || $event_tool != Bash ]]; then
                        skipped=$((skipped + 1))
                        continue
                fi
                total_cases=$((total_cases - 1))
                [[ -z $nshell_expect ]] || expect=$nshell_expect
        fi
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
        [[ -n $nshell && $modes == guard ]] && modes='claude codex'
        for mode in $modes; do
                run_one "$kind" "$mode" "$dir" "$event"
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
                run_one "$kind" "$mode" "$dir" "$override_event"
                got=$(outcome "$status")
                want=$([[ $expect == override ]] && echo allow || echo block)
                if [[ $got != "$want" ]]; then
                        fail "$id" "$mode" "with override prefix: expected $want, got $got" "$override_cmd"
                fi
        done
done

echo "cases: $total_cases, hook runs: $runs, failed: $failed, skipped: $skipped"
# A worker may find every case taken; the run that started it checks that all of them ran.
if [[ -z $claims && ($total_cases -eq 0 || $runs -eq 0) ]]; then
        echo 'run.sh: no cases ran' >&2
        exit 1
fi
[[ $failed -eq 0 ]]
