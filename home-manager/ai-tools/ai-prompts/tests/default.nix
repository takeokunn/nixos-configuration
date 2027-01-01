{
  runCommand,
  pkgs,
  python3,
  jq,
  coreutils,
  makeWrapper,
  lib,
  ai-prompts,
  mcpSpecJson,
}:
let
  prompts = ../.;
  shared = import ../../shared { inherit lib; };
  mcpSpecFile = pkgs.writeText "ai-mcp-spec.json" mcpSpecJson;

  gbrainHelperStub = pkgs.writeShellScript "gbrain-headers-stub" ''
    if [ "''${STUB_HELPER_EXIT:-0}" -ne 0 ]; then
      exit "$STUB_HELPER_EXIT"
    fi
    cat "$STUB_HELPER_FILE"
  '';

  mcpRemoteStub = pkgs.writeShellScript "mcp-remote-stub" ''
    exec ${python3}/bin/python3 -c 'import json, os, stat, sys; d = os.environ.get("MCP_REMOTE_CONFIG_DIR", ""); m = stat.S_IMODE(os.stat(d).st_mode) if d and os.path.exists(d) else None; open(os.environ["STUB_RECORD_FILE"], "w").write(json.dumps({"argv": sys.argv[1:], "auth_header": os.environ.get("AUTH_HEADER"), "config_dir": d, "config_dir_mode": m}))' "$@"
  '';

  codexBinStub = pkgs.writeShellScript "codex-bin-stub" ''
    exec ${python3}/bin/python3 -c 'import json, os, sys; open(os.environ["STUB_RECORD_FILE"], "w").write(json.dumps({"argv": sys.argv[1:], "codex_home": os.environ.get("CODEX_HOME"), "env_keys": sorted(os.environ.keys()), "keep_var": os.environ.get("KEEP_VAR")}))' "$@"
  '';

  codexTrustPassthrough = pkgs.writeShellScript "codex-trust-stub" ''
    exe="$1"
    shift
    exec "$exe" "$@"
  '';

  gbrainBridge = shared.mkGbrainMcpStdio {
    inherit pkgs jq coreutils;
    headersHelper = gbrainHelperStub;
    mcpRemoteBin = "${mcpRemoteStub}";
    url = "http://127.0.0.1:3131/mcp";
    defaultStateHome = "fallback-state";
  };

  mkTestCodexWrapper =
    forwardEnvToNshell:
    "${
      shared.mkCodexWrapper {
        inherit pkgs makeWrapper forwardEnvToNshell;
        version = "0.0.0-test";
        codexPkg =
          pkgs.runCommand "codex-pkg-stub" { }
            "mkdir -p $out/bin && ln -s ${codexBinStub} $out/bin/codex";
        codexGhqTrust = codexTrustPassthrough;
        codexForcedFlags = [
          "-c"
          ''approval_policy="never"''
        ];
        codexHome = "/expected/default/codex-home";
      }
    }/bin/codex";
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
  python3 -I ${./long_run/diff_done.py} ${prompts}/long-run/template/done.sh ${./long_run/oracle.txt} &
  done_test=$!
  python3 -I ${./long_run/diff_ready.py} ${prompts}/long-run/template/plan.py &
  ready_test=$!
  python3 -I ${./long_run/land_test.py} ${prompts}/long-run/template/land.py &
  land_test=$!
  python3 -I ${./long_run/lint_test.py} ${prompts}/long-run/template/plan.py
  wait "$done_test"
  wait "$ready_test"
  wait "$land_test"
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
    cmp ${ai-prompts}/pi/skills/"$name"/SKILL.md ${ai-prompts}/dsh/skills/"$name"/SKILL.md
    cmp ${ai-prompts}/pi/skills/"$name"/SKILL.md ${ai-prompts}/antigravity/skills/"$name"/SKILL.md
    if grep -qx 'disable-model-invocation: true' ${ai-prompts}/claude-code/commands/"$name".md; then
      grep -qx 'disable-model-invocation: true' ${ai-prompts}/pi/skills/"$name"/SKILL.md
      test -f ${ai-prompts}/codex/skills/"$name"/agents/openai.yaml
      grep -qx '  allow_implicit_invocation: false' ${ai-prompts}/codex/skills/"$name"/agents/openai.yaml
    else
      if grep -qx 'disable-model-invocation: true' ${ai-prompts}/pi/skills/"$name"/SKILL.md; then exit 1; fi
      test ! -e ${ai-prompts}/codex/skills/"$name"/agents/openai.yaml
    fi
  done
  MCP_SPEC_FILE=${mcpSpecFile} \
  GBRAIN_BRIDGE=${lib.escapeShellArg (toString gbrainBridge)} \
  CODEX_WRAPPER=${lib.escapeShellArg (mkTestCodexWrapper false)} \
  CODEX_NSHELL_WRAPPER=${lib.escapeShellArg (mkTestCodexWrapper true)} \
  SCRUBBED_ENV_JSON='${builtins.toJSON shared.agentScrubbedEnvNames}' \
    python3 -I ${./check.py} --mcp
  touch "$out"
''
