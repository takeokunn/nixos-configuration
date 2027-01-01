{
  config,
  pkgs,
  lib,
  nurPkgs,
  mcp-servers-nix,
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

  nixMcpServers = shared.nixMcpServers {
    inherit mcp-servers-nix pkgs;
    inherit (config.home) homeDirectory;
  };

  pickStdioServer =
    server:
    builtins.intersectAttrs {
      command = null;
      args = null;
      env = null;
    } server;

  sharedMcpServers = shared.mcpServers {
    inherit nurPkgs;
    nshell = config.programs.nshell or { };
    isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  };

  antigravityMcpServers = {
    playwright = pickStdioServer nixMcpServers.playwright;
    chrome-devtools = pickStdioServer nixMcpServers.chrome-devtools;
    slite = {
      serverUrl = nixMcpServers.slite.url;
      disabledTools = shared.slite.destructiveMcpTools;
    };
    clickup = {
      serverUrl = nixMcpServers.clickup.url;
      disabledTools = shared.clickup.destructiveMcpTools;
    };
  }
  // sharedMcpServers
  // lib.optionalAttrs (sharedMcpServers ? open-design) {
    open-design = sharedMcpServers.open-design // {
      disabledTools = shared.openDesign.destructiveMcpTools;
    };
  };
in
{
  programs.antigravity-cli = {
    enable = true;
    package = antigravityWrapped;
    mutableSettings = true;
    mcpServers = antigravityMcpServers;
    permissions = {
      deny =
        map (t: "mcp(slite/${t})") shared.slite.destructiveMcpTools
        ++ map (t: "mcp(clickup/${t})") shared.clickup.destructiveMcpTools
        ++ map (t: "mcp(open-design/${t})") shared.openDesign.destructiveMcpTools;
      allow = [
        "mcp(gbrain/*)"
        "mcp(ast-grep/*)"
      ]
      ++ map (t: "mcp(open-design/${t})") shared.openDesign.readOnlyMcpTools;
    };
  };

  home.file.".gemini/config/AGENTS.md".source =
    builtins.seq (builtins.readFile "${ai-prompts}/antigravity/AGENTS.md") "${ai-prompts}/antigravity/AGENTS.md";
}
