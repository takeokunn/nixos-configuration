usage() {
        echo 'usage: qa-findings counts|list|render <ledger> | diff <old> <new>' >&2; exit 2
}
[[ $# -ge 2 ]] || usage
command=$1
shift
case "$command" in
counts | list | render) [[ $# -eq 1 ]] || usage ;;
diff) [[ $# -eq 2 ]] || usage ;;
*) usage ;;
esac
for ledger in "$@"; do
        if ! jq -e '
    def str: type == "string" and length > 0;
    def validfinding:
      . as $f | ($f.id|str) and ($f.track|str) and ($f.file|str) and
      ($f.line|type == "number") and
      (["critical","important","suggestion"] | index($f.severity)) != null and
      (["critical","important","suggestion"] | index($f.original_severity)) != null and
      (["proven","unproven","refuted","pre_existing"] | index($f.status)) != null and
      (["new","carried","resolved"] | index($f.disposition)) != null and
      ($f.category|str) and ($f.summary|str) and ($f.scenario|str) and
      ($f.proof|type == "object" and has("tier") and has("command") and has("output") and has("expected")) and
      ($f.refutation|type == "object" and has("result") and has("reason"));
    . as $l | type == "object" and .format_version == 1 and (.repository|str) and
    (.pr|type == "number") and (.head|str) and (.base|str) and (.merge_base|str) and
    (["review","full"] | index($l.depth)) != null and
    (.stack|type == "object" and has("base_branch") and has("parent_pr")) and (.intent|str) and (.base_tip|str) and (.base_commits|type == "array") and
    (.threads|type == "array" and all(.[]; has("url") and has("classification") and has("evidence"))) and
    (.tracks|type == "array" and all(.[]; has("name") and has("executed") and has("count"))) and
    (.probes|type == "array" and all(.[]; has("category") and has("result") and has("capture") and has("doctor"))) and
    (.findings|type == "array" and all(.[]; validfinding)) and
    ([.findings[].id] | length == (unique|length))
  ' "$ledger" >/dev/null; then
                echo "invalid ledger: $ledger (missing fields or invalid values)" >&2
                exit 1
        fi
done
case "$command" in
counts)
        jq '{total: (.findings|length), proven: ([.findings[]|select(.status=="proven" and .disposition!="resolved")]|length), unproven: ([.findings[]|select(.status=="unproven" and .disposition!="resolved")]|length), refuted: ([.findings[]|select(.status=="refuted" and .disposition!="resolved")]|length), pre_existing: ([.findings[]|select(.status=="pre_existing" and .disposition!="resolved")]|length), resolved: ([.findings[]|select(.disposition=="resolved")]|length)}' "$1"
        ;;
list)
        jq -r '.findings | sort_by(.track,.id)[] | "\(.track)\t\(.id)\t\(.status)\t\(.severity)\t\(.summary)"' "$1"
        ;;
render)
        jq -r 'def section($title;$status): "## \($title)\n", ([.findings[] | select(.status == $status and .disposition != "resolved") | "- [\(.severity)] \(.id) \(.file):\(.line) \(.summary)"] | if length == 0 then ["- なし"] else . end)[], ""; section("Review findings";"proven"), section("Unproven";"unproven"), section("Refuted";"refuted")' "$1"
        ;;
diff)
        jq -nr --slurpfile old "$1" --slurpfile new "$2" '
      "| 分類 | ID | 重要度 |", "|---|---|---|",
      ($old[0].findings | map({key:.id,value:.}) | from_entries) as $o |
      ($new[0].findings | map({key:.id,value:.}) | from_entries) as $n |
      (($o|keys) + ($n|keys) | unique[]) as $id |
      if $o[$id] == null then "| new | \($id) | \($n[$id].severity) |"
      elif $n[$id] == null or $n[$id].disposition == "resolved" then "| resolved | \($id) | \($o[$id].severity) |"
      elif $o[$id].severity != $n[$id].severity then "| severity changed | \($id) | \($o[$id].severity) → \($n[$id].severity) |"
      else "| carried | \($id) | \($n[$id].severity) |" end'
        ;;
esac
