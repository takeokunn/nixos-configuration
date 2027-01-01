#!/bin/bash
# PostToolUse hook that replaces GitHub-token-shaped strings in a tool's output with
# `[REDACTED:<rule>]` before the model sees them. Every string anywhere inside `.tool_response`
# (object, array, or bare string) is scanned; the rules are in `rules` below.
#
# The first argument selects the output shape:
#   claude (default)  hookSpecificOutput.updatedToolOutput (updatedMCPToolOutput for an `mcp__` tool)
#                     holding tool_response with only string values changed. Claude Code validates a
#                     built-in tool's replacement against that tool's output schema and falls back to
#                     the original on mismatch, so the shape must stay identical.
#   codex             {"decision":"block","reason":<redacted body>}: Codex hands the model only the
#                     reason. The body is tool_response itself when it is a string, else compact JSON.
#
# `filter` is not a hook: it prints any one JSON value with every string redacted, and exits non-zero
# when it cannot, so that its caller (nshell-mcp-proxy.py) can withhold the value.
#
# As a hook, no match prints nothing. Any failure of the hook itself (unreadable JSON, jq missing) also prints
# nothing and exits 0: stdout is recorded in the transcript and stderr may be shown, so neither may
# carry the input (jq's parse errors quote it), and an exit status other than 0 does not stop the
# output in either agent.
#
# jq 1.8 rejects a lone high UTF-16 surrogate escape (`\ud83d` cut from its pair, as in truncated
# output), which would let every token in the same response through. Only when the first parse fails,
# the raw text is reparsed with each lone surrogate escape turned into `�`; pairs are kept. The
# pattern only touches backslash runs before a surrogate-range `u`, so the retry costs no more than
# the first pass on ordinary output; the run's length tells an escape from an escaped backslash.
#
# Rule notes:
#   github-token and github-pat follow GitHub's documented prefixes and lengths.
#   nix-access-tokens covers nix.conf's space-separated host=token list. A value starting with a quote,
#     `$`, `(`, or a backtick is source code building the setting, not a token, and is left alone; a
#     value stops at whitespace, a quote, or a backtick so surrounding quoting survives.
#   credential-password matches only at a line start, the form `git credential fill` and credential
#     helpers print (`password=<value>`), so prose such as "set password=..." mid-line is left alone.
#   authorization-header requires a value of at least 8 characters that does not start with `$ ( " ' `
#     < {` (a variable, substitution, or placeholder) and that has a digit, an uppercase letter, or one
#     of `_+/=~` after its first character. Prose such as "authorization: basic authentication." has
#     none of those; tokens and base64 credentials practically always do. The value stops like above.

set -uo pipefail

mode="${1:-claude}"
case "$mode" in
claude | codex | filter) ;;
*) exit 0 ;;
esac

read -r -d '' defs <<'JQ'
def rules: [
  {name: "github-pat", re: "github_pat_[A-Za-z0-9_]{60,}"},
  {name: "github-token", re: "gh[pousr]_[A-Za-z0-9]{36,}"},
  {name: "nix-access-tokens", re: "access-tokens *= *[A-Za-z0-9./:_-]+=[^\\s\"'`$(][^\\s\"'`]*(?: +[A-Za-z0-9./:_-]+=[^\\s\"'`$(][^\\s\"'`]*)*"},
  {name: "credential-password", re: "(?m)^password=[^\\r\\n]+"},
  {name: "authorization-header", re: "(?i:authorization: *(?:token|bearer|basic) +)(?![$(\"'`<{])(?=[^\\s\"'`]{8})(?=[^\\s\"'`][^\\s\"'`]*[0-9A-Z_+/=~])[^\\s\"'`]+"}
];
def redact: reduce rules[] as $r (.; gsub($r.re; "[REDACTED:\($r.name)]"; "g"));

# b: the whole run of backslashes before `u` (odd length means the last one starts an escape);
# h: the surrogate's hex digits; l: a directly following low-surrogate escape.
def fix_surrogates:
  gsub("(?<!\\\\)(?<b>\\\\+)u(?<h>[dD][89a-fA-F][0-9a-fA-F]{2})(?<l>\\\\u[dD][c-fC-F][0-9a-fA-F]{2})?";
    (.b | length % 2 == 1) as $escape
    | (.h | test("^[dD][89abAB]")) as $high
    | .b + if $escape and $high and .l then "u" + .h + .l
           elif $escape then "ufffd" + (if .l then "\\ufffd" else "" end)
           else "u" + .h + (if .l then "\\ufffd" else "" end) end);

def main:
  .tool_response as $orig
  | ($orig | (.. | strings) |= redact) as $red
  | if $red == $orig then empty
    elif $mode == "codex" then
      {decision: "block", reason: (if ($red | type) == "string" then $red else ($red | tojson) end)}
    else
      {hookSpecificOutput: (
        {hookEventName: "PostToolUse"}
        + if ((.tool_name | strings) // "" | startswith("mcp__"))
          then {updatedMCPToolOutput: $red}
          else {updatedToolOutput: $red} end)}
    end;
JQ

program=main
failed=0
if [[ $mode == filter ]]; then
        program='(.. | strings) |= redact'
        failed=1
fi

# `read -d ''` stops at end of input (status 1) or at a NUL byte, which JSON text cannot contain.
IFS= read -r -d '' input
out=$(printf '%s' "$input" | jq -c --arg mode "$mode" "$defs $program" 2>/dev/null) ||
        out=$(printf '%s' "$input" | jq -c -R -s --arg mode "$mode" "$defs fix_surrogates | fromjson | $program" 2>/dev/null) ||
        exit "$failed"

if [[ -n $out ]]; then
        printf '%s\n' "$out"
elif [[ $mode == filter ]]; then
        exit 1
fi
exit 0
