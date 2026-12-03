# The fixture suite for block-destructive-git.sh and the Bash rules of rules.toml, as a flake check.
{
  lib,
  runCommand,
  bash,
  coreutils,
  git,
  gitleaks,
  jq,
  jujutsu,
  perl,
  python3,
  guardAndGuide,
}:
let
  hooks = ../.;
in
runCommand "ai-hooks-tests"
  {
    nativeBuildInputs = [
      bash
      coreutils
      git
      jq
      jujutsu
      perl
      python3
    ];
  }
  ''
    HOOK_SCRIPT=${hooks}/block-destructive-git.sh \
      RULES_FILE=${hooks}/rules.toml \
      CASES_FILE=${hooks}/tests/cases.jsonl \
      GUARD_BIN=${lib.getExe' guardAndGuide "guard-and-guide"} \
      GITLEAKS_BIN=${lib.getExe gitleaks} \
      bash ${hooks}/tests/run.sh
    touch $out
  ''
