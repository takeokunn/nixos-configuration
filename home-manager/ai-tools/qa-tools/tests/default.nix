{
  callPackage,
  runCommand,
  python3,
}:
let
  tools = callPackage ../packages.nix { };
in
runCommand "qa-tools-tests"
  {
    nativeBuildInputs = [ python3 ];
  }
  ''
    FINDINGS=${tools.findings}/bin/qa-findings \
      MERMAID=${tools.mermaid}/bin/qa-mermaid-check \
      python ${./test.py}
    PROSE_LINT=${tools.proseLint}/bin/prose-lint \
      PROSE_LINT_SRC=${../prose-lint/prose-lint} \
      python ${./test_prose_lint.py}
    touch $out
  ''
