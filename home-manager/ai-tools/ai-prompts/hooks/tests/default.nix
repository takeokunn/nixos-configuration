# The fixture suites for block-destructive-git.sh, the Bash rules of rules.toml, and the prose hooks
# (prose-gate.sh, prose-stop.sh, require-pr-screenshot.sh), as a flake check.
{
  lib,
  callPackage,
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
  proseLint = (callPackage ../../../qa-tools/packages.nix { }).proseLint;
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
      proseLint
    ];
  }
  ''
    set -o pipefail
    JOBS=$((NIX_BUILD_CORES > 0 ? NIX_BUILD_CORES : 4)) \
      HOOK_SCRIPT=${hooks}/block-destructive-git.sh \
      EVALUATOR_HOOK=${hooks}/guard-evaluator.sh \
      RULES_FILE=${hooks}/rules.toml \
      CASES_FILE=${hooks}/tests/cases.jsonl \
      GUARD_BIN=${lib.getExe' guardAndGuide "guard-and-guide"} \
      GITLEAKS_BIN=${lib.getExe gitleaks} \
      bash ${hooks}/tests/run.sh | tee $out
    EVALUATOR_HOOK=${hooks}/guard-evaluator.sh bash ${hooks}/tests/run-evaluator-boundary.sh
    EVALUATOR_HOOK=${hooks}/guard-evaluator.sh CASES_FILE=${hooks}/tests/cases.jsonl \
      python3 ${hooks}/tests/evaluator-mutations.py
    for hook in gate stop shot; do
      PROSE_LINT_BIN=${lib.getExe proseLint} bash ${hooks}/tests/run-prose-hooks.sh $hook
    done
  ''
