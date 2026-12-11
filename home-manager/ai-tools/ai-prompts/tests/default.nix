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
  require ${prompts}/commands/define/SKILL.md "confirm it exits nonzero"

  # done.sh decides when a long run may complete, so its exit status is checked against each items.md shape.
  expect() {
    want=$1
    shift
    work=$(mktemp -d)
    cp ${prompts}/long-run/template/done.sh "$work/"
    printf '%s\n' "$@" >"$work/items.md"
    touch "$work/present"
    got=0
    bash "$work/done.sh" "$work" ''${id_prefix:-} >/dev/null 2>&1 || got=$?
    if [ "$got" -ne "$want" ]; then
      echo "done.sh exited $got, want $want, for: $*" >&2
      fail=1
    fi
  }
  expect 0 '- [x] I-01 | a | run: - | check: test -f present' '- [x] I-02 | b | run: - | check: echo ok | grep -q ok'
  expect 1 '- [x] I-01 | a | run: - | check: test -f missing'
  expect 1 '- [x] I-01 | a | run: - | check: true' '- [ ] I-02 | b | run: - | check: true'
  expect 2 '# no items'
  expect 2 '- [x] I-01 no check command'
  id_prefix=S1- expect 0 '- [x] S1-01 | a | run: - | check: true' '- [ ] S2-01 | b | run: - | check: true'
  id_prefix=S3- expect 2 '- [x] S1-01 | a | run: - | check: true'
  expect 1 "$(grep '^- \[' ${prompts}/long-run/template/items.md)"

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
