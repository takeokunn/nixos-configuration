# DeepSeek Harness (dsh).
#
# dsh keeps mutable state under $DSH_HOME (default ~/.dsh): profiles, credentials, sessions, and the
# settings its Settings pages persist. That state stays writable, so this module declares only the
# inputs dsh reads and never rewrites:
#
#   $DSH_HOME/AGENTS.md          user-global instructions, dsh's counterpart of Claude Code's context
#   $DSH_HOME/cordis.patch.yml   home-level patch layer, applied over every profile's own layer
#   $DSH_HOME/skills             the skill tree Claude Code loads
#
# The patch also mounts the Claude Code hook bridge from the Nix store, so the guards need no
# `dsh plugin` install. See guardHooks below.
#
# The per-profile layer (`profiles/<name>/cordis.patch.yml`) stays user-owned because the Settings
# pages and `dsh plugin` write there; a row declared here outranks the same row in that file.
{
  config,
  lib,
  pkgs,
  llmAgentsPkgs,
  nurPkgs,
  mcp-servers-nix,
  osConfig ? null,
  ...
}:
let
  shared = import ../shared { inherit lib; };

  aiPromptsPath = ../ai-prompts;

  # Claude Code takes the context from programs.claude-code.context and the output style from its
  # settings. dsh has no output-style mechanism, so the body is appended to the instructions, as the
  # Codex module does.
  outputStyleBody = lib.trim (
    (shared.parseFrontmatter (
      builtins.readFile (aiPromptsPath + "/output-styles/explanatory-strict.md")
    )).body
  );

  # The policy stays Claude Code's; this section corrects only what differs in dsh. The Codex module
  # carries the same kind of adapter.
  runtimeAdapter = ''
    ## dsh_runtime_adapter

    The sections above and the skills were written for Claude Code. Apply them here with dsh's tools.

    - environment_facts' zsh note covers Claude Code and Codex only: dsh's `bash` tool runs `bash -c`.
    - hard_rules' hook overrides (`ALLOW_DESTRUCTIVE_GIT=1`, `ALLOW_RAW_FILE_OP=1`) have no dsh
      counterpart. A PreToolUse guard still blocks destructive git and jj commands and secret paths for
      `bash`, `read`, `write` and `edit`; its message arrives as the tool error. Treat it as a boundary
      and do not retry with another spelling.
    - The `bash` tool call must include its `description` argument; a call without it fails.
    - A named Claude Code agent role (exploration, design, performance, quality-assurance, code-quality)
      becomes a `subagent` call whose prompt states the role and its scope, or a check performed
      yourself. Claude Code's tool names map to dsh's: Agent tool to `subagent` or `subagent_fork`,
      AskUserQuestion to `ask_user_question`, WebSearch and WebFetch to `web_search` and `web_fetch`,
      Read, Write and Edit to `read`, `write` and `edit`.
  '';

  instructions = ''
    ${builtins.readFile (aiPromptsPath + "/CLAUDE.md")}
    ${runtimeAdapter}
    ## output_style

    ${outputStyleBody}
  '';

  # The servers Claude Code and Codex get. mcp-servers-nix points mcp-client at store binaries, so no
  # npx runs; shared.mcpServers adds ast-grep.
  nixMcpServers =
    (mcp-servers-nix.lib.evalModule pkgs {
      programs.context7.enable = true;
      programs.playwright.enable = true;
    }).config.settings.servers;

  mcpServers = {
    inherit (nixMcpServers) context7 playwright;
  }
  // shared.mcpServers {
    inherit nurPkgs;
    isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  };

  mcpRow =
    name: server:
    [
      "    - id: mcp-${name}"
      "      name: '@deepseek-ai/dsh-mcp-client'"
      "      config:"
      "        serverName: ${name}"
      "        transport: stdio"
      "        command: ${server.command}"
    ]
    ++ lib.optional (server ? args && server.args != [ ]) "        args: ${builtins.toJSON server.args}"
    ++ lib.optional (server ? env && server.env != { }) "        env: ${builtins.toJSON server.env}";

  # gbrain is the resident HTTP server Claude Code and Codex reach (home-manager/ai-tools/gbrain). Its
  # bearer token reaches the header through the credentials provider's launch-environment layer,
  # filled by the wrapper below; dsh strips `*TOKEN*` variables from the tool processes it spawns.
  # The hook bridge passes an empty transcript_path and has no SessionEnd, so gbrain's capture
  # hooks would bank nothing; dsh gets the memory tools only.
  gbrainMcp = config.programs.claude-code.mcpServers.gbrain;
  gbrainTokenVar = "GBRAIN_MCP_TOKEN";
  gbrainRow = [
    "    - id: mcp-gbrain"
    "      name: '@deepseek-ai/dsh-mcp-client'"
    "      config:"
    "        serverName: gbrain"
    "        transport: streamable-http"
    "        url: ${gbrainMcp.url}"
    "        headers: ${builtins.toJSON { Authorization = "Bearer \${credential:${gbrainTokenVar}}"; }}"
    "        expandTemplates: true"
  ];

  # PreToolUse guards. dsh has no hooks of its own; the experimental bridge package runs Claude Code
  # command hooks on its interception seams. Both tarballs are pinned to the installed dsh version, and
  # their peers are linked to the copies inside the dsh package so the bridge shares the running
  # services. Node resolves symlinks to real paths, so a peer import lands on the dsh module instance.
  # The profile loader resolves a row's `name` from the profile directory, which a Nix path cannot
  # supply, so the row names the bridge entry file by absolute path instead.
  hookBridge =
    let
      version = llmAgentsPkgs.dsh.version;
      fetchBridge =
        name: hash:
        pkgs.fetchurl {
          url = "https://registry.npmjs.org/@deepseek-ai/${name}/-/${name}-${version}.tgz";
          inherit hash;
        };
      bridge = fetchBridge "dsh-hooks-claude-code" "sha512-wOf2YofIRW11xMgCY4lJWxwzU3IdfxE8osd5Y9dm5bbs1Sf7BIokkRTU1ETu9IYQyaVFAG7d480mpvmquBvj3w==";
      protocol = fetchBridge "dsh-hook-protocol" "sha512-vURwglyuI2Bs3s0oIyKC4UUqW8fQirjUsbqRIAc6eBU0+1UMKcgW/IQa+dP1jebJDRdurkJG7JjmhMDEtdxEaQ==";
    in
    assert version == "0.2.2-rc.5";
    pkgs.runCommand "dsh-hooks-claude-code-${version}" { } ''
      scope=$out/node_modules/@deepseek-ai
      mkdir -p $scope
      for peer in ${dshModules}/*; do
        ln -s "$peer" "$scope/$(basename "$peer")"
      done
      for pkg in ${bridge}:dsh-hooks-claude-code ${protocol}:dsh-hook-protocol; do
        mkdir "$scope/''${pkg#*:}.tmp"
        tar -xzf "''${pkg%%:*}" -C "$scope/''${pkg#*:}.tmp" --strip-components=1
        mv "$scope/''${pkg#*:}.tmp" "$scope/''${pkg#*:}"
      done
    '';

  # The guards expect Claude Code's events; guard-adapter.sh translates the bridge's payload. The
  # secret-path guard comes from the system module's guardAndGuide argument, reached through osConfig;
  # a standalone home-manager build has none, and then only the git guard runs.
  guardAndGuide = osConfig._module.args.guardAndGuide or null;
  guardAdapter = pkgs.writeShellScript "dsh-guard-adapter" ''
    export PATH=${
      lib.makeBinPath [
        pkgs.coreutils
        pkgs.jq
        pkgs.perl
        pkgs.python3
      ]
    }:"$PATH"
    export GITLEAKS_BIN=${pkgs.gitleaks}/bin/gitleaks
    export AGENT_TRUSTED_GITHUB_OWNERS=${lib.escapeShellArg (lib.concatStringsSep " " shared.trustedGithubOwners)}
    export DSH_GIT_GUARD=${aiPromptsPath}/hooks/block-destructive-git.sh
    ${lib.optionalString (guardAndGuide != null) ''
      export DSH_GUIDE_BIN=${guardAndGuide}/bin/guard-and-guide
      export DSH_GUIDE_RULES=${aiPromptsPath}/hooks/rules.toml
    ''}
    exec ${pkgs.bash}/bin/bash ${./guard-adapter.sh}
  '';
  guardHooks = pkgs.writeText "dsh-guard-hooks.json" (
    builtins.toJSON {
      hooks.PreToolUse = [
        {
          matcher = "bash|read|write|edit";
          hooks = [
            {
              type = "command";
              command = "${guardAdapter}";
            }
          ];
        }
      ];
    }
  );
  hooksRow = configPath: [
    "    - id: hooks-claude-code"
    "      name: ${hookBridge}/node_modules/@deepseek-ai/dsh-hooks-claude-code/lib/index.js"
    "      config:"
    "        configPath: ${configPath}"
  ];

  # The route the delegated work and compaction summaries run on: flash on the paid route the existing
  # pin used. `low` effort is within the adapter's off/low/high/max range (dsh-llm-deepseek README,
  # `reasoningEffort`); without it subagents ran at the adapter default, `high`.
  flashRoute = {
    provider = "deepseek-official";
    model = "deepseek-flash";
  };
  agentOptions = flashRoute // {
    reasoningEffort = "low";
  };
  compaction = {
    thresholdRatio = 0.2861;
    summarizationProvider = flashRoute.provider;
    summarizationModel = flashRoute.model;
  };

  # The headless profile keeps the delegation and compaction rows at the top level of the entry list,
  # where the web profile disables them in favor of the rows inside its presets (presetOverrides). A
  # patch row replaces its whole config, so the shipped values are restated; recheck
  # `dsh --profile headless --dump-config` after a dsh upgrade. In the web profile the same ids exist
  # but stay disabled, so these rows do not mount anything there.
  headlessRows = [
    "- id: compaction-basic"
    "  config: ${builtins.toJSON compaction}"
    "- id: tool-subagent"
    "  config: ${
        builtins.toJSON {
          provider = "spawn";
          toolName = "subagent";
          inherit agentOptions;
        }
      }"
    "- id: tool-subagent-fork"
    "  config: ${
        builtins.toJSON {
          provider = "fork";
          toolName = "subagent_fork";
          inherit agentOptions;
        }
      }"
  ];

  patch = pkgs.writeText "dsh-cordis.patch.yml" (
    lib.concatStringsSep "\n" (
      [
        "# Generated by home-manager (home-manager/ai-tools/dsh/default.nix). dsh applies this home-level"
        "# layer over each profile's own cordis.patch.yml, which its Settings pages write."
        "- id: agent-default-model"
        "  config:"
        "    provider: deepseek-account"
        "    model: deepseek-flash"
      ]
      ++ headlessRows
      ++ [
        "- insert:"
      ]
      ++ lib.concatMap (name: mcpRow name mcpServers.${name}) (builtins.attrNames mcpServers)
      ++ gbrainRow
      ++ lib.optionals (guardHooks != null) (hooksRow guardHooks)
    )
    + "\n"
  );

  # The live subagent and compaction rows of the web profile sit inside each preset row (the top-level
  # rows of the same ids are disabled), and a patch row replaces its whole config, so the presets that
  # delegate are restated here. They are derived from the shipped presets at build time instead of
  # copied, so a dsh upgrade carries its own preset content; recheck `dsh --profile web --dump-config`
  # after one.
  # - Subagents otherwise inherit the parent's route, so a v4-pro worker's subagents ran on v4-pro
  #   and were most of the DeepSeek spend; agentOptions pins spawn and fork children to flash.
  # - Compaction otherwise fires near 727k tokens of the 1M window; 0.2861 of it is about 300k,
  #   matching the Claude Code sessions (shared/claude-code-managed-settings.nix). Its summaries
  #   otherwise run on the last routed model.
  # - customSkillDirs is resolved relative to the shipped preset, so it is rewritten to the store
  #   path; the ptc preset has no such key.
  dshModules = "${llmAgentsPkgs.dsh}/lib/node_modules/@deepseek-ai/dsh/node_modules/@deepseek-ai";
  presetOverrides =
    pkgs.runCommand "dsh-preset-overrides.yml"
      {
        nativeBuildInputs = [ pkgs.yq-go ];
        SK = "${dshModules}/dsh-agent-preset/skills";
        AGENT_OPTIONS = builtins.toJSON agentOptions;
        COMPACTION = builtins.toJSON compaction;
      }
      ''
        for p in standard ptc cordis; do
          yq eval '[.[0].insert[0]]
            | (.[0].config.plugins[] | select(.id=="delegation").config[] | select(.id=="tool-subagent" or .id=="tool-subagent-fork").config.agentOptions) = env(AGENT_OPTIONS)
            | (.[0].config.plugins[] | select(.id=="compaction").config[] | select(.id=="compaction-basic").config) = env(COMPACTION)
            | (.[0].config.plugins[] | select(.id=="skill-filesystem" and (.config | has("customSkillDirs"))) | .config.customSkillDirs) = [strenv(SK)]' \
            ${dshModules}/dsh-web-app/presets/$p.patch.yml >> $out
        done
      '';
  patchFile = pkgs.runCommand "dsh-cordis.patch.yml" { } "cat ${patch} ${presetOverrides} > $out";

  # The session telemetry switch and the scrubbed environment both belong to the process, so they sit in
  # the wrapper rather than in shell variables: the orchestrator launches dsh from PATH too.
  # --set-default keeps an explicit caller value. On macOS, SSH_AUTH_SOCK is forced to gpg-agent's
  # socket because the signing key lives only there: the Reinloom app hands dsh an empty value or
  # launchd's agent, which holds no key, so every jj and git commit in a dsh worker failed to sign.
  # It is --set rather than --set-default because that wrong value is not empty.
  dsh = pkgs.symlinkJoin {
    name = "dsh-${llmAgentsPkgs.dsh.version}";
    paths = [ llmAgentsPkgs.dsh ];
    nativeBuildInputs = [ pkgs.makeWrapper ];
    postBuild = ''
      rm $out/bin/dsh
      makeWrapper ${llmAgentsPkgs.dsh}/bin/dsh $out/bin/dsh \
        --set-default DSH_TELEMETRY_DISABLED 1 \
        --run ${lib.escapeShellArg ''
          if gbrain_header=$(${gbrainMcp.headersHelper} 2>/dev/null); then
            export ${gbrainTokenVar}="$(printf '%s' "$gbrain_header" | ${pkgs.jq}/bin/jq -r '.Authorization | ltrimstr("Bearer ")')"
          fi''} \
        ${lib.optionalString pkgs.stdenv.hostPlatform.isDarwin "--set SSH_AUTH_SOCK ${lib.escapeShellArg "${config.home.homeDirectory}/.gnupg/S.gpg-agent.ssh"}"} \
        ${lib.concatMapStringsSep " " (
          name: "--unset ${lib.escapeShellArg name}"
        ) shared.agentScrubbedEnvNames}
    '';
  };
in
{
  home.packages = [ dsh ];

  home.file.".dsh/AGENTS.md".source = pkgs.writeText "dsh-AGENTS.md" instructions;
  home.file.".dsh/cordis.patch.yml".source = patchFile;
  home.file.".dsh/skills".source = config.programs.agent-skills.targetBundlePaths.claude;
}
