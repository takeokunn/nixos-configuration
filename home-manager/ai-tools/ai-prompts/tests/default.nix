# Invariants of the always-loaded prompt text, as a flake check: lines the user would otherwise retype in
# every task stay present, strings naming removed mechanisms stay absent, and CLAUDE.md stays within
# its byte budget, so a rule added there costs a rule removed.
{ runCommand }:
let
  prompts = ../.;
  skills = ../../agent-skills/skills;
in
runCommand "ai-prompts-invariants" { } ''
  fail=0
  require() {
    # Joined to one line first: the prose is hard-wrapped, and a phrase may span a line break.
    tr '\n' ' ' <"$1" | grep -qF -- "$2" || { echo "missing in $1: $2" >&2; fail=1; }
  }
  forbid() {
    # This file names the forbidden strings, so its own directory is skipped.
    if grep -rnF --exclude-dir=tests -- "$1" ${prompts} ${skills}; then
      echo "forbidden string present: $1" >&2
      fail=1
    fi
  }

  claude=${prompts}/CLAUDE.md
  require "$claude" "remove AI slop"
  require "$claude" "A PR body is brief"
  require "$claude" "The default bar is the thorough result"
  require "$claude" "no backward-compatibility shim"
  require "$claude" "pushing it to the default branch"
  require "$claude" "Estimate effort only when asked"
  require ${prompts}/commands/define/SKILL.md "adopt the recommended option"
  require ${skills}/pull-request/SKILL.md "is only a ceiling"

  forbid "ALLOW_RAW_FILE_OP"
  forbid "Ask the user about every design branch"
  forbid "or record the gap as an assumption"
  forbid "becomes a recorded assumption"

  budget=10626
  size=$(wc -c <"$claude")
  if [ "$size" -gt "$budget" ]; then
    echo "CLAUDE.md is $size bytes, over the $budget byte budget: remove a rule before adding one" >&2
    fail=1
  fi

  [ "$fail" -eq 0 ]
  echo "CLAUDE.md: $size of $budget bytes"
  touch $out
''
