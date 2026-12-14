#!/usr/bin/env bash
set -euo pipefail

hook=${EVALUATOR_HOOK:-$(dirname "$0")/../guard-evaluator.sh}
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

expect_block() {
        local input=$1 status=0
        printf '%s' "$input" | bash "$hook" >/dev/null 2>"$tmp/error" || status=$?
        if [[ $status != 2 ]]; then
                printf 'boundary: expected exit 2, got %s\n' "$status" >&2
                exit 1
        fi
}

expect_block '{'
expect_block '{"tool_name":"Bash","tool_input":{}}'
expect_block '{"tool_name":"Bash","tool_input":{"command":3}}'
expect_block '{"tool_name":"","tool_input":{}}'
expect_block '{"tool_name":"Edit","tool_input":{}}'
expect_block '{"tool_name":"mcp__example__read","tool_input":{"nested":{"path":"/home/example/.local/state/reinloom-eval/a"}}}'
printf '#!/bin/sh\nexit 127\n' >"$tmp/perl"
chmod +x "$tmp/perl"
export PATH="$tmp:$PATH"
expect_block '{"tool_name":"Bash","tool_input":{"command":"echo ok"}}'
echo 'evaluator boundary cases: 7, failed: 0'
