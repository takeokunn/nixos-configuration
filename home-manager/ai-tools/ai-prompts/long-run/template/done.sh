#!/usr/bin/env bash
# Exits 0 only when every selected item in items.md is checked and its check command exits 0.
# Exit 3: every other selected item passed and at least one is skipped ([-]) with a reason and evidence in pending.md.
# Exit 1: a selected item is unchecked or its check failed. Exit 2: bad arguments, items.md missing,
# a malformed item line, or no item selected.
# Usage: done.sh <workdir> [<item ID prefix>]   e.g. done.sh /path/to/worktree S1-
set -uo pipefail

plan_dir=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
items="$plan_dir/items.md"
workdir="${1:-}"
prefix="${2:-}"

if [[ -z "$workdir" || ! -d "$workdir" ]]; then
        echo "done.sh: workdir argument missing or not a directory: '${workdir}'" >&2
        exit 2
fi
if [[ ! -f "$items" ]]; then
        echo "done.sh: $items not found" >&2
        exit 2
fi

item_re='^- \[([ xX-])\] ([^|]+)\|.*\| *check: *(.+)$'
item_like='^[[:space:]]*([-*+]|[0-9]+[.)])[[:space:]]*\['
count=0
status=0
skipped=0

skip_recorded() {
        [[ -f "$plan_dir/pending.md" ]] && awk -v id="$1" '
                /^## / { on = ($2 == id || index($2, id "：") == 1); next }
                on && /^- 理由：(許可なし|hook の拒否|判定の不具合|反復の上限|外部の要因|依存の項目)$/ { reason = 1 }
                on && /^- 証拠：[^ \t]/ && !/^- 証拠：<[^>]*>[ \t]*$/ { evidence = 1 }
                END { exit !(reason && evidence) }' "$plan_dir/pending.md"
}

while IFS= read -r line || [[ -n "$line" ]]; do
        [[ "$line" =~ $item_like ]] || continue
        if [[ ! "$line" =~ $item_re ]]; then
                echo "MALFORMED: $line" >&2
                exit 2
        fi
        mark="${BASH_REMATCH[1]}"
        check="${BASH_REMATCH[3]}"
        read -r id <<<"${BASH_REMATCH[2]}"
        if [[ -z "$id" ]]; then
                echo "MALFORMED: $line" >&2
                exit 2
        fi
        [[ "$id" == "$prefix"* ]] || continue
        count=$((count + 1))
        if [[ "$mark" == " " ]]; then
                echo "OPEN: $id"
                status=1
                continue
        fi
        if [[ "$mark" == "-" ]]; then
                if skip_recorded "$id"; then
                        echo "SKIPPED: $id"
                        skipped=1
                else
                        echo "UNRECORDED: $id has no reason and evidence in pending.md"
                        status=1
                fi
                continue
        fi
        if (cd "$workdir" && bash -c "$check") </dev/null >/dev/null 2>&1; then
                echo "PASS: $id"
        else
                echo "FAIL: $id (exit $?) check: $check"
                status=1
        fi
done <"$items"

if [[ "$count" -eq 0 ]]; then
        echo "done.sh: no items${prefix:+ with ID prefix '$prefix'} in $items" >&2
        exit 2
fi
if [[ "$status" -eq 0 && "$skipped" -eq 1 ]]; then
        exit 3
fi
exit "$status"
