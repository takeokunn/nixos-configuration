{
  runCommand,
  python3,
  lib,
}:
let
  prompts = ../.;
  shared = import ../../shared { inherit lib; };
in
runCommand "ai-prompts-invariants" { nativeBuildInputs = [ python3 ]; } ''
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
      exit 1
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
  echo "long-run done.sh: 8 fixtures"
  tr '\n' ' ' <${prompts}/commands/define/SKILL.md | grep -qF 'confirm it exits nonzero'
  python3 ${./check.py} ${prompts} ${../../agent-skills/skills} '${builtins.toJSON shared.trustedGithubOwners}'
  touch "$out"
''
