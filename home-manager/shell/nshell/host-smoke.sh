#!/usr/bin/env bash
check_login_shell=false
case "$#" in
0) ;;
1) if [[ "$1" == --check-login-shell ]]; then check_login_shell=true; else
        printf 'usage: nshell-host-smoke [--check-login-shell]\n' >&2; exit 2
fi ;;
*)
        printf 'usage: nshell-host-smoke [--check-login-shell]\n' >&2; exit 2
        ;;
esac

scratch=$(mktemp -d)
scratch=$(cd "$scratch" && pwd -P)
socket="nshell-smoke-$$"
trap 'tmux -L "$socket" kill-server 2>/dev/null || true; rm -rf "$scratch"' EXIT
mkdir -p "$scratch/data" "$scratch/login-home"

wait_for() {
        local pane=$1 expected=$2
        local attempt
        for ((attempt = 0; attempt < 100; attempt++)); do
                if tmux -L "$socket" capture-pane -p -t "$pane" | grep -Fq "$expected"; then
                        return 0
                fi
                sleep 0.1
        done
        printf 'nshell-host-smoke: timed out waiting for %s\n' "$expected" >&2
        return 1
}

wait_until_absent() {
        local pane=$1 unexpected=$2
        local attempt
        for ((attempt = 0; attempt < 100; attempt++)); do
                if ! tmux -L "$socket" capture-pane -p -t "$pane" | grep -Fq "$unexpected"; then
                        return 0
                fi
                sleep 0.1
        done
        printf 'nshell-host-smoke: timed out clearing %s\n' "$unexpected" >&2
        return 1
}

send_line() {
        tmux -L "$socket" send-keys -t "$1" -l "$2"
        tmux -L "$socket" send-keys -t "$1" Enter
}

shell_path=$(command -v nshell)
tmux -L "$socket" -f /dev/null new-session -d -x 240 -y 50 -s login \
        env -i "HOME=$scratch/login-home" "USER=$USER" "$(command -v bash)" -c \
        "exec -a -nshell \"\$1\"" login "$shell_path"
send_line login 'command -v nix; command -v git; command -v jj; printf "LOGIN_%s\n" "COMPLETE"'
wait_for login LOGIN_COMPLETE
login_output=$(tmux -L "$socket" capture-pane -p -t login)
for executable in nix git jj; do
        printf '%s\n' "$login_output" | grep -Eq "/$executable([[:space:]]|$)"
done
nshell -lc 'command -v nix' >/dev/null

tmux -L "$socket" new-session -d -x 240 -y 50 -s interactive \
        env -u NO_COLOR "XDG_DATA_HOME=$scratch/data" TERM=xterm-256color COLORTERM=truecolor "$shell_path"
send_line interactive 'printf "PROMPT_%s\n" "READY"'
wait_for interactive PROMPT_READY
color_detected=false
for ((attempt = 0; attempt < 100; attempt++)); do
        if tmux -L "$socket" capture-pane -e -p -t interactive | grep -Fq $'\033[38;2;189;147;249m'; then
                color_detected=true
                break
        fi
        sleep 0.1
done
if ! "$color_detected"; then
        printf 'nshell-host-smoke: dracula prompt color not detected\n' >&2
        exit 1
fi

tmux -L "$socket" send-keys -t interactive -l 'printf "VI_%s\n" "READY'
tmux -L "$socket" send-keys -t interactive C-b C-f
tmux -L "$socket" send-keys -t interactive -l '"'
tmux -L "$socket" send-keys -t interactive Enter
wait_for interactive VI_READY

mkdir -p "$scratch/completion-unique"
tmux -L "$socket" send-keys -t interactive -l "cd $scratch/completion-uni"
tmux -L "$socket" send-keys -t interactive Tab Enter Enter
send_line interactive 'pwd; printf "TAB_%s\n" "DONE"'
wait_for interactive TAB_DONE
tmux -L "$socket" capture-pane -p -t interactive | grep -Fq "$scratch/completion-unique"

mkdir -p "$scratch/direnv-project"
printf '%s\n' 'export NSHELL_SMOKE_VALUE=READY' >"$scratch/direnv-project/.envrc"
XDG_DATA_HOME="$scratch/data" direnv allow "$scratch/direnv-project"
send_line interactive "cd $scratch/direnv-project"
send_line interactive "printf 'DIRENV_%s\\n' \"\$NSHELL_SMOKE_VALUE\""
wait_for interactive DIRENV_READY

mkdir -p "$scratch/zoxide-unique"
XDG_DATA_HOME="$scratch/data" zoxide add "$scratch/zoxide-unique"
send_line interactive 'cd /'
send_line interactive 'z zoxide-unique; pwd; printf "ZOXIDE_%s\n" "DONE"'
wait_for interactive ZOXIDE_DONE
tmux -L "$socket" capture-pane -p -t interactive | grep -Fq "$scratch/zoxide-unique"

mkdir -p "$scratch/ghq/a/b"
jj git init --colocate "$scratch/ghq/a/b/repo" >/dev/null
tmux -L "$socket" new-session -d -x 240 -y 50 -s repo \
        env "XDG_DATA_HOME=$scratch/data" "GHQ_ROOT=$scratch/ghq" "$shell_path"
send_line repo 'printf "GHQ_%s\n" "READY"'
wait_for repo GHQ_READY
tmux -L "$socket" send-keys -t repo C-o
wait_for repo "$scratch/ghq/a/b/repo"
tmux -L "$socket" send-keys -t repo Enter
send_line repo 'pwd; printf "GHQ_%s\n" "DONE"'
wait_for repo GHQ_DONE
tmux -L "$socket" capture-pane -p -t repo | grep -Fq "$scratch/ghq/a/b/repo"

if command -v yazi >/dev/null; then
        mkdir -p "$scratch/yazi/only"
        send_line interactive "y $scratch/yazi"
        wait_for interactive only
        tmux -L "$socket" send-keys -t interactive l q
        send_line interactive 'pwd; printf "YAZI_%s\n" "DONE"'
        wait_for interactive YAZI_DONE
        tmux -L "$socket" capture-pane -p -t interactive | grep -Fq "$scratch/yazi/only"
else
        printf 'nshell-host-smoke: yazi is unavailable; skipped\n' >&2
fi

send_line interactive 'printf "HISTORY_%s\n" "MARKER"'
wait_for interactive HISTORY_MARKER
tmux -L "$socket" send-keys -t interactive C-l
wait_until_absent interactive HISTORY_MARKER
tmux -L "$socket" send-keys -t interactive C-r
tmux -L "$socket" send-keys -t interactive -l 'HISTORY_'
wait_for interactive '履歴: HISTORY_'
wait_for interactive 'HISTORY_%s'
tmux -L "$socket" send-keys -t interactive Escape
wait_until_absent interactive '履歴:'

send_line interactive 'sleep 30'
sleep 1
tmux -L "$socket" send-keys -t interactive C-z
send_line interactive 'jobs; printf "JOBS_%s\n" "DONE"'
wait_for interactive JOBS_DONE
if ! tmux -L "$socket" capture-pane -p -t interactive | grep -i -q stopped; then
        tmux -L "$socket" capture-pane -p -t interactive >&2
        printf 'nshell-host-smoke: stopped job not detected\n' >&2
        exit 1
fi
send_line interactive fg
sleep 1
tmux -L "$socket" send-keys -t interactive C-c
send_line interactive 'printf "FG_%s\n" "DONE"'
wait_for interactive FG_DONE
tmux -L "$socket" send-keys -t interactive C-l
wait_until_absent interactive Stopped
send_line interactive 'jobs; printf "AFTER_%s\n" "FG"'
wait_for interactive AFTER_FG
if tmux -L "$socket" capture-pane -p -t interactive | grep -i -q stopped; then
        printf 'nshell-host-smoke: job remained stopped after fg\n' >&2
        exit 1
fi

printf '%s\n' '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"smoke","version":"1"}}}' |
        nshell --mcp | jq -e 'select(.id == 1 and .result.protocolVersion != null)' >/dev/null

if command -v claude >/dev/null; then
        nix_path=$(nshell -lc 'command -v nix')
        gh_path=$(nshell -lc 'command -v gh')
        if claude_result=$(timeout 180 nshell --command '(^claude -p --allowedTools Bash --output-format json "Use Bash to run command -v nix and command -v gh. Return both paths.")'); then
                printf '%s\n' "$claude_result" | jq -e --arg nix "$nix_path" --arg gh "$gh_path" \
                        '.result | type == "string" and contains($nix) and contains($gh)' >/dev/null
        elif printf '%s\n' "$claude_result" | jq -e '.api_error == "no_credential"' >/dev/null 2>&1; then
                printf 'nshell-host-smoke: Claude Code is not logged in; skipped\n' >&2
        else
                printf 'nshell-host-smoke: Claude Code failed\n' >&2
                exit 1
        fi
else
        printf 'nshell-host-smoke: Claude Code is unavailable; skipped\n' >&2
fi

if command -v codex >/dev/null; then
        codex_events=$(
                cd "$scratch/ghq/a/b/repo" || exit 1
                timeout 180 nshell --command '(^codex exec --json "Run echo ok in the shell.")'
        )
        printf '%s\n' "$codex_events" | jq -se \
                'any(.[]; .type == "item.completed" and .item.type == "command_execution" and .item.exit_code == 0 and (.item.aggregated_output | contains("ok")))' >/dev/null
else
        printf 'nshell-host-smoke: Codex is unavailable; skipped\n' >&2
fi

if [[ "$(uname -s)" == Darwin ]] && command -v emacs >/dev/null; then
        NSHELL_SMOKE_SHELL="$shell_path" NSHELL_SMOKE_DATA="$scratch/data" \
                timeout 30 emacs --batch --load "$NSHELL_SMOKE_EMACS_CHECK"
fi

if "$check_login_shell"; then
        case "$(uname -s)" in
        Darwin) registered_shell=$(dscl . -read "/Users/$USER" UserShell | awk '{print $2}') ;;
        Linux) registered_shell=$(getent passwd "$USER" | cut -d: -f7) ;;
        *)
                printf 'nshell-host-smoke: unsupported platform\n' >&2; exit 1
                ;;
        esac
        test "$(basename "$registered_shell")" = nshell
        "$SHELL" -lc 'command -v nix' >/dev/null
        python3 "$NSHELL_SMOKE_HISTORY_CHECK"
fi

printf 'nshell-host-smoke: checks passed\n'
