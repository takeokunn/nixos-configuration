{
  config,
  lib,
  pkgs,
  nurPkgs,
  llmAgentsPkgs,
  mcp-servers-nix,
  ai-prompts,
  ...
}:
let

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

  nixMcpServers = shared.nixMcpServers {
    inherit mcp-servers-nix pkgs;
    inherit (config.home) homeDirectory;
  };

  pickMcpServer =
    server:
    builtins.intersectAttrs {
      command = null;
      args = null;
      env = null;
      url = null;
    } server;

  sharedMcpServers = shared.mcpServers {
    inherit nurPkgs;
    nshell = config.programs.nshell or { };
    isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
    guardedNshell = {
      inherit pkgs;
      agent = "codex";
    };
  };

  # disabled_tools is Codex-only, so it is added here rather than in shared.mcpServers, which Claude
  # Code also reads.
  codexMcpServers = {
    playwright = pickMcpServer nixMcpServers.playwright;
    chrome-devtools = pickMcpServer nixMcpServers.chrome-devtools;
    slite = pickMcpServer nixMcpServers.slite // {
      disabled_tools = shared.slite.destructiveMcpTools;
    };
    clickup = pickMcpServer nixMcpServers.clickup // {
      disabled_tools = shared.clickup.destructiveMcpTools;
    };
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
    shell_environment_policy.exclude = shared.codexEnvExclude;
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

  codexHome =
    if config.home.preferXdgDirectories then
      "${config.xdg.configHome}/codex"
    else
      "${config.home.homeDirectory}/.codex";

  # The version in the name lets programs.codex choose the TOML layout from lib.getVersion.
  codexWrapped = shared.mkCodexWrapper {
    inherit
      pkgs
      codexGhqTrust
      codexForcedFlags
      codexHome
      ;
    inherit (pkgs) makeWrapper;
    inherit (llmAgentsPkgs.codex) version;
    codexPkg = llmAgentsPkgs.codex;
    forwardEnvToNshell = sharedMcpServers ? nshell;
  };

  useDarwinLaunchdEnv = pkgs.stdenv.hostPlatform.isDarwin && config.home.preferXdgDirectories;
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

  # macOS GUI apps inherit launchd's environment rather than hm-session-vars.sh, so they would
  # otherwise inspect ~/.codex instead of ~/.config/codex.
  launchd.agents.codex-home-env = lib.mkIf useDarwinLaunchdEnv {
    enable = true;
    config = {
      ProgramArguments = [
        "/bin/launchctl"
        "setenv"
        "CODEX_HOME"
        codexHome
      ];
      RunAtLoad = true;
    };
  };

  home.activation.codexLaunchdEnv = lib.mkIf useDarwinLaunchdEnv (
    lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      if [ -z "''${DRY_RUN:-}" ]; then
        /bin/launchctl setenv CODEX_HOME ${lib.escapeShellArg codexHome} || true
      fi
    ''
  );
}
