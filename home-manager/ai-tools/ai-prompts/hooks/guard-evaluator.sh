#!/usr/bin/env bash
set -euo pipefail

input=$(cat)
event=$(printf '%s' "$input" | jq -er -s 'if length == 1 and (.[0] | type) == "object" and (.[0].tool_name | type) == "string" and (.[0].tool_input | type) == "object" then .[0] else error("invalid event") end') || { echo 'Evaluator guard: invalid event; blocked.' >&2; exit 2; }
tool=$(jq -r '.tool_name' <<<"$event")
case $tool in
        Bash) value=$(jq -er '.tool_input.command | select(type == "string")' <<<"$event") || { echo 'Evaluator guard: invalid command; blocked.' >&2; exit 2; } ;;
        Read|Edit|Write|MultiEdit|NotebookEdit) value=$(jq -er '(.tool_input.file_path // .tool_input.notebook_path) | select(type == "string")' <<<"$event") || { echo 'Evaluator guard: invalid path; blocked.' >&2; exit 2; } ;;
        *) exit 0 ;;
esac

evaluator='/reinloom\.git/\.worktrees/[^/]+/scripts/(orchestration-eval\.mjs|concierge-eval\.mjs|orchestration-eval/(?!records/)|concierge-eval/(?!records/)|evaluator/)'
if printf '%s' "$value" | perl -ne 'exit !m{/(?:\.local/state/reinloom-eval)(?:/|$)}'; then
        cat >&2 <<'MSG'
❌ Holdout access blocked

The reserved evaluation data cannot be read or changed from an agent tool.

Use instead:
  Ask the operator to run the evaluation through its approved runner.

There is no override for this block.
MSG
        exit 2
fi
if ! printf '%s' "$value" | EVALUATOR_PATTERN="$evaluator" perl -ne 'exit !m{$ENV{EVALUATOR_PATTERN}}'; then exit 0; fi
if [[ $tool == Read ]]; then exit 0; fi
if [[ $tool == Bash ]]; then
        [[ $value =~ ^ALLOW_EVALUATOR_EDIT=1[[:space:]] ]] && exit 0
        if ! printf '%s' "$value" | perl -ne 'exit !/(?:^|[\s;&|])(?:sed|perl)\s+(?:[^\n]*?\s)?-i(?:\b|[[:punct:]])|(?:^|[\s;&|])(?:tee|cp|mv|rm|install|truncate)\b|(?:^|[\s;&|])aitools\s+(?:write|edit|replace|copy|move|rm)\b|(?:^|[^<])>{1,2}/'; then exit 0; fi
fi
cat >&2 <<'MSG'
❌ Evaluator write blocked

The evaluator is protected from unintended changes.

Use instead:
  Read the evaluator or ask the operator to authorize its update.

If the operator has authorized the update, use Bash with this prefix:
  ALLOW_EVALUATOR_EDIT=1 <your command>
MSG
exit 2
