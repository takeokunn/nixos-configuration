{
  writeShellApplication,
  jq,
  coreutils,
  buildNpmPackage,
  makeWrapper,
  nodejs,
}:
{
  findings = writeShellApplication {
    name = "qa-findings";
    runtimeInputs = [
      jq
      coreutils
    ];
    text = builtins.readFile ./qa-findings.sh;
  };
  mermaid = buildNpmPackage {
    pname = "qa-mermaid-check";
    version = "1.0.0";
    src = ./mermaid-check;
    npmDepsHash = "sha256-gmO0EbCZyk4MY+LYVP/BQXinVdGpKKICp2TighDQBlg=";
    dontNpmBuild = true;
    nativeBuildInputs = [ makeWrapper ];
    installPhase = ''
      runHook preInstall
      mkdir -p $out/lib/qa-mermaid-check $out/bin
      cp -r node_modules check-mermaid.mjs $out/lib/qa-mermaid-check/
      makeWrapper ${nodejs}/bin/node $out/bin/qa-mermaid-check \
        --add-flags "$out/lib/qa-mermaid-check/check-mermaid.mjs"
      runHook postInstall
    '';
  };
}
