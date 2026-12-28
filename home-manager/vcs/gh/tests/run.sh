#!/usr/bin/env bash
# Usage: guard-table.sh GUARD. Runs only the guard's command-line policy, never gh, over every command below
# with ALLOW_GH_MERGE unset, 0 and 1; prints "allow|block <env> <command>" lines.
set -uo pipefail
policy=$(sed -n "/^check_agent_command() {/,/^}/p" "$1")
grep -q 'pr merge' <<<"$policy" || {
        echo "no merge policy in $1" >&2; exit 2
}
while IFS= read -r line; do
        read -ra words <<<"$line"
        for allow in unset 0 1; do
                (
                        unset ALLOW_GH_MERGE DIRENV_IN_ENVRC
                        [[ $allow == unset ]] || ALLOW_GH_MERGE=$allow
                        eval "$policy"
                        block() { exit 9; }
                        refuse_token_to_direnv() { exit 9; }
                        check_agent_command "${words[@]}"
                        exit 0
                ) >/dev/null 2>&1
                case $? in 0) echo "allow $allow $line" ;; 9) echo "block $allow $line" ;; *) echo "error $allow $line" ;; esac
        done
done <<'CASES'
pr merge 1
pr merge 1 --squash
pr merge 1 --admin
pr merge 1 --admin=true
pr -R example/repo merge 1
pr --repo=example/repo merge 1 --admin
pr --squash merge 1
pr view 1
pr create --draft
pr ready 1
repo delete example/repo
repo view example/repo
auth token
auth status
auth status --show-token
auth logout
alias set x y
extension install x
extension exec x
config get oauth_token
config get editor
release create v1
issue comment 1
unknown-command
--repo example/repo pr merge 1
CASES
