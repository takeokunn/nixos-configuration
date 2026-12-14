#!/usr/bin/env bash
# Pins hook-bridge.json to the dsh version M4-Max gets from the locked llm-agents input.
set -euo pipefail

dir=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$dir/../../.." && pwd)

version=$(nix eval --raw --impure --expr \
        "(builtins.getFlake \"path:$root\").inputs.llm-agents.packages.aarch64-darwin.dsh.version")

integrity() {
        curl -fsS "https://registry.npmjs.org/@deepseek-ai/$1/$version" | jq -er .dist.integrity
}

hooks=$(integrity dsh-hooks-claude-code)
protocol=$(integrity dsh-hook-protocol)

jq -n --arg version "$version" --arg hooks "$hooks" --arg protocol "$protocol" \
        '{version: $version, hashes: {"dsh-hooks-claude-code": $hooks, "dsh-hook-protocol": $protocol}}' \
        >"$dir/hook-bridge.json"
