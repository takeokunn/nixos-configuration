{
  writeShellApplication,
  jq,
  coreutils,
  buildNpmPackage,
  makeWrapper,
  nodejs,
  runCommand,
  python3,
  imagemagick,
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
  proseLint = runCommand "prose-lint" { meta.mainProgram = "prose-lint"; } ''
    install -Dm755 ${./prose-lint/prose-lint} $out/bin/prose-lint
    substituteInPlace $out/bin/prose-lint \
      --replace-fail '#!/usr/bin/env -S python3 -I' '#!${python3.interpreter} -I'
  '';
  prShotBox =
    let
      python = python3.withPackages (ps: [ ps.pillow ]);
    in
    runCommand "pr-shot-box" { meta.mainProgram = "pr-shot-box"; } ''
      install -Dm755 ${./pr-shot-box/pr-shot-box} $out/bin/pr-shot-box
      substituteInPlace $out/bin/pr-shot-box \
        --replace-fail '#!/usr/bin/env -S python3 -I' '#!${python.interpreter} -I' \
        --replace-fail '@magick@' '${imagemagick}/bin/magick'
    '';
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
