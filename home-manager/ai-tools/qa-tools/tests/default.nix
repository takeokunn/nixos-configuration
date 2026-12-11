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
    touch $out
  ''
