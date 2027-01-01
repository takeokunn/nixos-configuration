{
  callPackage,
  runCommand,
  python3,
}:
let
  tools = callPackage ../packages.nix { };
  python = python3.withPackages (ps: [ ps.pillow ]);
in
runCommand "qa-tools-tests"
  {
    nativeBuildInputs = [ python ];
  }
  ''
    FINDINGS=${tools.findings}/bin/qa-findings \
      MERMAID=${tools.mermaid}/bin/qa-mermaid-check \
      python ${./test.py}
    PROSE_LINT=${tools.proseLint}/bin/prose-lint \
      PROSE_LINT_SRC=${../prose-lint/prose-lint} \
      python ${./test_prose_lint.py}
    PR_SHOT_BOX=${tools.prShotBox}/bin/pr-shot-box \
      PR_SHOT_BOX_SRC=${../pr-shot-box/pr-shot-box} \
      python ${./test_pr_shot_box.py}
    python ${./test_efficiency.py} ${tools.efficiency}/bin
    python ${./test_efficiency_regressions.py} ${tools.efficiency}/bin
    touch $out
  ''
