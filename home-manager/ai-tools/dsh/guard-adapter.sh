#!/usr/bin/env bash
# PreToolUse adapter between the dsh Claude Code hook bridge and the guards Claude Code runs.
#
# The bridge writes {"tool_name":"bash","tool_input":{...},"cwd":...} to stdin, naming dsh's tools in
# lower case. The guards expect Claude Code's names and shapes, so this script translates the event,
# then runs:
#   1. DSH_EVALUATOR_GUARD (guard-evaluator.sh) for every tool: exit 2 blocks with a reason.
#   2. DSH_GIT_GUARD (block-destructive-git.sh) for `bash`: exit 2 blocks with the reason on stderr.
#   3. DSH_GUIDE_BIN (guard-and-guide) for every tool: a denial is JSON on stdout with exit 0.
# The bridge blocks on exit 2 with stderr as the reason, and reads a hookSpecificOutput denial from
# stdout on exit 0. Any other exit is a non-blocking error to the bridge, so every failure here
# becomes exit 2: a guard that cannot judge must not pass the call.
#
# Environment: DSH_EVALUATOR_GUARD and DSH_GIT_GUARD (script paths, required), DSH_GUIDE_BIN and
# DSH_GUIDE_RULES (optional pair).
set -u

deny() {
        printf '%s\n' "$1" >&2
        exit 2
}

payload=$(cat) || deny "dsh guard adapter: cannot read the hook payload; the call is blocked."

# Slurped so that an empty payload or several concatenated documents fail instead of translating
# nothing or only one of them.
event=$(
        jq -sc '
    if length == 1 and (.[0] | type) == "object" and (.[0].tool_name | type) == "string"
       and (.[0].tool_name | length) > 0
    then .[0] else error("expected exactly one JSON object with a tool_name") end
    | def abs($dir): if . == "" then $dir elif startswith("/") then . else $dir + "/" + . end;
    def str($v): if ($v | type) == "string" then $v else error("expected a string") end;
    (.cwd // "") as $cwd
    | .tool_input as $in
    | {hook_event_name: "PreToolUse", session_id: (.session_id // ""), cwd: $cwd}
      + (if .tool_name == "bash" then
           {tool_name: "Bash",
            cwd: (($in.workdir // "") | str(.) | abs($cwd)),
            tool_input: {command: str($in.command), description: ($in.description // "")}}
         elif .tool_name == "read" then
           {tool_name: "Read", tool_input: {file_path: (str($in.file_path // $in.path) | abs($cwd))}}
         elif .tool_name == "write" then
           {tool_name: "Write",
            tool_input: {file_path: (str($in.file_path // $in.path) | abs($cwd)), content: ($in.content // "")}}
         elif .tool_name == "edit" then
           {tool_name: "Edit",
            tool_input: {file_path: (str($in.file_path // $in.path) | abs($cwd)),
                         old_string: ($in.old_string // ""), new_string: ($in.new_string // "")}}
         else error("unsupported tool")
         end)
  ' <<<"$payload"
) || deny "dsh guard adapter: cannot translate the tool call into a Claude Code event; the call is blocked."

tool=$(jq -r '.tool_name' <<<"$event") || deny "dsh guard adapter: cannot read the translated event; the call is blocked."

reason=$(bash "$DSH_EVALUATOR_GUARD" <<<"$event" 2>&1 >/dev/null) && rc=0 || rc=$?
if [ "$rc" -ne 0 ]; then
        deny "${reason:-guard-evaluator failed; the call is blocked.}"
fi

if [ "$tool" = Bash ]; then
        # stderr is captured as the reason; stdout is discarded because only the exit status and reason matter.
        reason=$(bash "$DSH_GIT_GUARD" claude <<<"$event" 2>&1 >/dev/null) && rc=0 || rc=$?
        if [ "$rc" -ne 0 ]; then
                deny "${reason:-block-destructive-git exited with status $rc and no message; the call is blocked.}"
        fi
fi

if [ -n "${DSH_GUIDE_BIN:-}" ]; then
        verdict=$("$DSH_GUIDE_BIN" --config "$DSH_GUIDE_RULES" <<<"$event") || deny "guard-and-guide failed; the call is blocked."
        [ -z "$verdict" ] || printf '%s\n' "$verdict"
fi
exit 0
