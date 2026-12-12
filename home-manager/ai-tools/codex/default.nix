{
  config,
  pkgs,
  nurPkgs,
  llmAgentsPkgs,
  mcp-servers-nix,
  ai-prompts,
  ...
}:
let
  inherit (pkgs) lib;

  shared = import ../shared { inherit lib; };

  # The codex target of github:takeokunn/ai-prompts writes each agent as a Codex agent file.
  agentFileAttrs =
    lib.mapAttrs'
      (file: _: {
        name = "codex/agents/${file}";
        value = {
          source = "${ai-prompts}/codex/agents/${file}";
          force = true;
        };
      })
      (
        lib.filterAttrs (file: type: type == "regular" && lib.hasSuffix ".toml" file) (
          builtins.readDir "${ai-prompts}/codex/agents"
        )
      );

  nixMcpServers =
    (mcp-servers-nix.lib.evalModule pkgs {
      imports = [ (shared.browserMcpModule { inherit (config.home) homeDirectory; }) ];
      programs.context7.enable = true;
    }).config.settings.servers;

  pickMcpServer =
    server:
    builtins.intersectAttrs {
      type = null;
      command = null;
      args = null;
      env = null;
      url = null;
    } server;

  sharedMcpServers = shared.mcpServers {
    inherit nurPkgs;
    isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  };

  # disabled_tools is Codex-only, so it is added here rather than in shared.mcpServers, which Claude
  # Code also reads.
  codexMcpServers = {
    context7 = pickMcpServer nixMcpServers.context7;
    playwright = pickMcpServer nixMcpServers.playwright;
    chrome-devtools = pickMcpServer nixMcpServers.chrome-devtools;
  }
  // sharedMcpServers
  // lib.optionalAttrs (sharedMcpServers ? open-design) {
    open-design = sharedMcpServers.open-design // {
      disabled_tools = shared.openDesign.destructiveMcpTools;
    };
  };

  codexSettings = {
    model = "gpt-6.1-sol";
    model_reasoning_effort = "medium";
    # The 32 KiB default truncates larger AGENTS.md files: a 43 KB one reached the model without its
    # trailing sections, including rules the agent was meant to follow.
    project_doc_max_bytes = 65536;
    # Compacts well before the window fills: every request re-reads the whole context, and main
    # sessions that grew past 300k tokens were the costliest per turn.
    model_auto_compact_token_limit = 300000;
    # Nix manages the codex package; disable the built-in updater.
    check_for_update_on_startup = false;
    suppress_unstable_features_warning = true;
    analytics = {
      enabled = false;
    };
    feedback = {
      enabled = false;
    };
    # A second layer behind the wrapper's unsets, for launches that bypass the wrapper. It covers
    # only this CODEX_HOME's config.toml, which Codex can rewrite. Patterns are wildcards, not regexes.
    shell_environment_policy.exclude = [
      "NIX_CONFIG"
      "GH_*"
      "GITHUB_*"
    ];
    mcp_servers = lib.mapAttrs (
      _: server: lib.filterAttrs (_: v: v != null && v != [ ] && v != { }) server
    ) codexMcpServers;
    # Spawned subagents (the built-in worker, explorer and default roles) otherwise inherit the
    # parent's model and effort, and they used about 69% of Codex tokens in Reinloom runs. An agent
    # file's own model still overrides these defaults.
    agents = {
      default_subagent_model = "gpt-6.1-terra";
      default_subagent_reasoning_effort = "medium";
    };
  };

  # The wrapper limits automatic trust to the configured owners; see ghq-trust.sh.
  codexGhqTrust = pkgs.writeShellScript "codex-ghq-trust" (
    builtins.replaceStrings
      [ "@trustedGithubOwners@" ]
      [
        (lib.escapeShellArgs shared.trustedGithubOwners)
      ]
      (builtins.readFile ./ghq-trust.sh)
  );

  # approval_policy and sandbox_mode are command-line overrides, not settings: config.toml is mutable
  # and Codex can rewrite it, while a -c flag always wins over it.
  codexForcedFlags = [
    "-c"
    ''approval_policy="never"''
    "-c"
    ''sandbox_mode="danger-full-access"''
  ];

  # The version in the name lets programs.codex choose the TOML layout from lib.getVersion.
  codexWrapped = pkgs.symlinkJoin {
    name = "codex-${llmAgentsPkgs.codex.version}";
    paths = [ llmAgentsPkgs.codex ];
    nativeBuildInputs = [ pkgs.makeWrapper ];
    postBuild = ''
      rm $out/bin/codex
      makeWrapper ${codexGhqTrust} $out/bin/codex --add-flags ${lib.escapeShellArg "${llmAgentsPkgs.codex}/bin/codex ${lib.escapeShellArgs codexForcedFlags}"} ${
        lib.concatMapStringsSep " " (
          name: "--unset ${lib.escapeShellArg name}"
        ) shared.agentScrubbedEnvNames
      }
    '';
  };
in
{
  programs.codex = {
    enable = true;
    package = codexWrapped;
    # config.toml stays writable: Codex records project trust, hook trust and model notices in it.
    # Declared values win on every activation.
    mutableSettings = true;
    settings = codexSettings;
    context = builtins.readFile "${ai-prompts}/codex/AGENTS.md";
    # Safety hooks and deny rules live only in /etc/codex/requirements.toml.
  };

  xdg.configFile = agentFileAttrs;
}
