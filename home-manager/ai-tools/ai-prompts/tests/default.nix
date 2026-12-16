{
  runCommand,
  python3,
  lib,
  ai-prompts,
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
  CONTROL_CHART=${prompts}/long-run/template/control-chart.py python3 -I ${./control_chart_test.py}
  python3 -I ${./control_chart_mutants.py} ${prompts}/long-run/template/control-chart.py ${./control_chart_test.py}
  for file in claude-code/CLAUDE.md codex/AGENTS.md pi/AGENTS.md dsh/AGENTS.md antigravity/AGENTS.md; do
    python3 ${./check.py} ${ai-prompts}/$file '${builtins.toJSON shared.trustedGithubOwners}'
  done
  # agent-skills installs the shared skills to every target from claude-code/skills.
  for skill in ${ai-prompts}/claude-code/skills/*/; do
    name=$(basename "$skill")
    for target in codex pi antigravity; do
      diff -r "$skill" ${ai-prompts}/$target/skills/"$name"
    done
  done
  for name in ${lib.escapeShellArgs (shared.commandNames ai-prompts)}; do
    cmp ${ai-prompts}/codex/skills/"$name"/SKILL.md ${ai-prompts}/antigravity/skills/"$name"/SKILL.md
  done
  touch "$out"
''
