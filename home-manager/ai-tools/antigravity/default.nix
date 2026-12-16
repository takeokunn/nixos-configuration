{
  pkgs,
  lib,
  llmAgentsPkgs,
  ai-prompts,
  ...
}:
let
  shared = import ../shared { inherit lib; };
  antigravityWrapped = pkgs.symlinkJoin {
    name = "antigravity-cli-${llmAgentsPkgs.antigravity-cli.version}";
    paths = [ llmAgentsPkgs.antigravity-cli ];
    nativeBuildInputs = [ pkgs.makeWrapper ];
    postBuild = ''
      rm $out/bin/agy
      makeWrapper ${llmAgentsPkgs.antigravity-cli}/bin/agy $out/bin/agy \
        --set AGY_CLI_DISABLE_AUTO_UPDATE true ${
          lib.concatMapStringsSep " " (
            name: "--unset ${lib.escapeShellArg name}"
          ) shared.agentScrubbedEnvNames
        }
    '';
  };
in
{
  home.packages = [ antigravityWrapped ];
  home.file.".gemini/config/AGENTS.md".source =
    builtins.seq (builtins.readFile "${ai-prompts}/antigravity/AGENTS.md") "${ai-prompts}/antigravity/AGENTS.md";
}
