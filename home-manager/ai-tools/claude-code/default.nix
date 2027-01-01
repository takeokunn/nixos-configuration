{
  config,
  lib,
  pkgs,
  nurPkgs,
  mcp-servers-nix,
  llmAgentsPkgs,
  ai-prompts,
  ...
}:
let
  aiPromptsPath = ../ai-prompts;

  shared = import ../shared { inherit lib; };

  # The postFixup override below adds NODE_EXTRA_CA_CERTS to the claude wrapper's environment. When
  # the launching process sets CLAUDE_CODE_PROVIDER_MANAGED_BY_HOST, Claude Code ignores the
  # managed-settings entry for it (shared/claude-code-managed-settings.nix explains why the bundle is
  # needed) and logs "skipping settings-sourced NODE_EXTRA_CA_CERTS under host-managed provider".
  # --set-default lets a caller's own value win. The same splice also unsets
  # shared.agentScrubbedEnvNames, so tokens in the launching shell never reach Claude Code's commands.
  #
  # The flags go into upstream's single wrapProgram call, right after its --argv0 flag, because
  # wrapping a second time renames the process. The assert fails evaluation when upstream rewrites
  # that call, instead of silently dropping the bundle and the unsets.
  wrapperSplicePoint = "--argv0 claude";
  claude-code-fixed = llmAgentsPkgs.claude-code.overrideAttrs (old: {
    doInstallCheck = false;
    postFixup =
      assert lib.assertMsg (lib.hasInfix wrapperSplicePoint old.postFixup)
        "llm-agents claude-code: postFixup no longer contains `${wrapperSplicePoint}`, where NODE_EXTRA_CA_CERTS and the env unsets are spliced in";
      builtins.replaceStrings
        [ wrapperSplicePoint ]
        [
          (
            "${wrapperSplicePoint} \\\n      --set-default NODE_EXTRA_CA_CERTS ${shared.claudeCodeCaBundle}"
            + lib.concatMapStrings (
              name: " \\\n      --unset ${lib.escapeShellArg name}"
            ) shared.agentScrubbedEnvNames
          )
        ]
        old.postFixup;
  });

  agentNames = map (lib.removeSuffix ".md") (
    builtins.attrNames (
      lib.filterAttrs (name: type: type == "regular" && lib.hasSuffix ".md" name) (
        builtins.readDir "${ai-prompts}/claude-code/agents"
      )
    )
  );

  readFiles =
    dir: names:
    builtins.listToAttrs (
      map (name: {
        inherit name;
        value = builtins.readFile "${dir}/${name}.md";
      }) names
    );
in
{
  programs.claude-code.enable = true;
  programs.claude-code.package = claude-code-fixed;
  # Pinned: the module's default moves to the XDG config directory once home.stateVersion reaches 26.11
  # or home.preferXdgDirectories is set, and the managed hook commands hardcode this path.
  programs.claude-code.configDir = "${config.home.homeDirectory}/.claude";
  programs.claude-code.context = builtins.readFile "${ai-prompts}/claude-code/CLAUDE.md";
  # mutableSettings merges the declared keys into a writable `~/.claude/settings.json` on activation
  # instead of placing a read-only store symlink, so Claude Code can still persist a `/model` choice
  # and tools can still install hook entries there. Declared keys win on every activation.
  # `hooks` is deliberately not declared: the merge replaces arrays, which would erase hook entries
  # other tools installed. Policy (hooks, permissions, env) lives in the managed-settings file,
  # `shared/claude-code-managed-settings.nix`; the hook scripts below land in `~/.claude/hooks/`,
  # where those managed settings reference them.
  programs.claude-code.mutableSettings = true;
  programs.claude-code.settings = {
    model = "opus";
    # Medium is the default to revisit: return to high when cclens shows more failed or stuck sessions.
    modelSettings.claude-opus-5-5.effortLevel = "medium";
  };

  programs.claude-code.agents = readFiles "${ai-prompts}/claude-code/agents" agentNames;

  programs.claude-code.commands = lib.genAttrs (shared.commandNames ai-prompts) (
    name: builtins.readFile "${ai-prompts}/claude-code/commands/${name}.md"
  );

  programs.claude-code.outputStyles = readFiles "${ai-prompts}/claude-code/output-styles" [
    "explanatory-strict"
  ];

  programs.claude-code.hooks.block-destructive-git = pkgs.writeShellScript "block-destructive-git" ''
    # Keep jj on the caller's PATH so the scan uses the same binary as the push.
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
    exec ${pkgs.bash}/bin/bash ${aiPromptsPath}/hooks/block-destructive-git.sh "$@"
  '';
  programs.claude-code.hooks.aitools-rewrite = builtins.readFile "${aiPromptsPath}/hooks/aitools-rewrite.sh";
  programs.claude-code.hooks.require-pr-skill = pkgs.writeShellScript "require-pr-skill" ''
    export PATH=${
      lib.makeBinPath [
        pkgs.coreutils
        pkgs.gnugrep
        pkgs.jq
      ]
    }:"$PATH"
    exec ${pkgs.bash}/bin/bash ${aiPromptsPath}/hooks/require-pr-skill.sh
  '';

  programs.claude-code.mcpServers =
    shared.nixMcpServers {
      inherit mcp-servers-nix pkgs;
      inherit (config.home) homeDirectory;
    }
    // shared.mcpServers {
      inherit nurPkgs;
      nshell = config.programs.nshell or { };
      isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
      guardedNshell = {
        inherit pkgs;
        agent = "claude";
      };
    };
}
