# The fixture suites for block-destructive-git.sh, the Bash rules of rules.toml, and the prose hooks
# (prose-gate.sh, prose-stop.sh, require-pr-screenshot.sh), as a flake check. The same Bash cases run
# again as nshell `run` calls, through the managed settings and the nshell MCP proxy.
{
  lib,
  pkgs,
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
  nshell,
}:
let
  hooks = ../.;
  proseLint = (callPackage ../../../qa-tools/packages.nix { }).proseLint;
  shared = import ../../../shared { inherit lib; };
  claudeManaged = import ../../../../../shared/claude-code-managed-settings.nix {
    inherit lib pkgs guardAndGuide;
    homeDirectory = "@HOME@";
  };
  codexManaged = import ../../../../../shared/codex-managed-settings.nix {
    inherit pkgs guardAndGuide;
    homeDirectory = "@HOME@";
  };
  wiring = pkgs.writeText "nshell-hook-wiring.json" (
    builtins.toJSON {
      claude = {
        inherit (claudeManaged.hooks) PreToolUse;
        inherit (claudeManaged.permissions) deny;
      };
      codex = {
        inherit (codexManaged.hooks) PreToolUse;
        forbidden = map (rule: map (part: part.token) rule.pattern) codexManaged.rules.prefix_rules;
      };
    }
  );
  proxy =
    agent:
    lib.getExe (
      shared.mkNshellMcpProxy {
        inherit pkgs agent;
        nshellPackage = nshell;
        # The build host's own policy must not decide the result.
        policy = pkgs.writeText "nshell-policy" shared.nshellToolMatcher;
      }
    );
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
    for cases in cases nshell-cases; do
      JOBS=$((NIX_BUILD_CORES > 0 ? NIX_BUILD_CORES : 4)) \
        NSHELL_ADAPTER=${hooks}/nshell-adapter.py \
        HOOK_SCRIPT=${hooks}/block-destructive-git.sh \
        EVALUATOR_HOOK=${hooks}/guard-evaluator.sh \
        RULES_FILE=${hooks}/rules.toml \
        CASES_FILE=${hooks}/tests/$cases.jsonl \
        GUARD_BIN=${lib.getExe' guardAndGuide "guard-and-guide"} \
        GITLEAKS_BIN=${lib.getExe gitleaks} \
        bash ${hooks}/tests/run.sh | tee -a $out
    done
    WIRING=${wiring} HOOKS=${hooks} python3 ${hooks}/tests/nshell-wiring-test.py
    PROXY_CLAUDE=${proxy "claude"} PROXY_CODEX=${proxy "codex"} \
      PROXY_SCRIPT=${hooks}/nshell-mcp-proxy.py NSHELL_BIN=${lib.getExe' nshell "nshell"} \
      python3 ${hooks}/tests/nshell-proxy-test.py
    EVALUATOR_HOOK=${hooks}/guard-evaluator.sh bash ${hooks}/tests/run-evaluator-boundary.sh
    EVALUATOR_HOOK=${hooks}/guard-evaluator.sh CASES_FILE=${hooks}/tests/cases.jsonl \
      python3 ${hooks}/tests/evaluator-mutations.py
    for hook in gate stop shot; do
      PROSE_LINT_BIN=${lib.getExe proseLint} bash ${hooks}/tests/run-prose-hooks.sh $hook
    done
  ''
