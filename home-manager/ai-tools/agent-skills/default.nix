{
  config,
  pkgs,
  lib,
  paredit-cli-skills,
  aitools-skills,
  yomiyasu-skill,
  ai-prompts,
  ...
}:
let
  shared = import ../shared { inherit lib; };
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;

  # Mirrors the CODEX_HOME that programs.codex exports (home.preferXdgDirectories puts it at ~/.config/codex);
  # the activation environment may not export it.
  codexSkillsDest = "\${CODEX_HOME:-$HOME/.config/codex}/skills";
in
{
  programs.agent-skills.enable = true;

  # github:takeokunn/ai-prompts writes one directory per target. A skill id may come from only one
  # source, so the skills every target shares come from the claude-code directory; the generator
  # writes them identically for each target, which checks.ai-prompts asserts.
  programs.agent-skills.sources.custom.path = ai-prompts;
  programs.agent-skills.sources.custom.subdir = "claude-code/skills";
  programs.agent-skills.sources.custom.filter.maxDepth = 1;
  programs.agent-skills.sources."paredit-cli".path = paredit-cli-skills;
  programs.agent-skills.sources."paredit-cli".subdir = "skills";
  programs.agent-skills.sources."aitools".path = aitools-skills;
  programs.agent-skills.sources."aitools".subdir = "skills";
  # Upstream ships the skill twice with identical SKILL.md, scripts and references (checked at the
  # locked rev): at the repository root and under skills/yomiyasu/. The nested copy is installed so the
  # bundle excludes the root's tests/, articles/ and evals/.
  programs.agent-skills.sources."yomiyasu".path = yomiyasu-skill;
  programs.agent-skills.sources."yomiyasu".subdir = "skills";
  # Claude Code serves the commands as slash commands; the other agents use skills. Codex's carry
  # agents/openai.yaml, while pi, dsh and Antigravity use disable-model-invocation. These sources
  # are directories of the input, not generated ones: agent-skills reads a source's directory during
  # evaluation, so a generated source is import-from-derivation, which fails when the machine cannot
  # build for the host being evaluated (a Mac evaluating the Linux host X13Gen2).
  # Their directories repeat the shared skills, so their catalog ids carry a prefix that keeps them
  # apart from the custom source's.
  programs.agent-skills.sources."codex-commands".path = ai-prompts;
  programs.agent-skills.sources."codex-commands".subdir = "codex/skills";
  programs.agent-skills.sources."codex-commands".filter.maxDepth = 1;
  programs.agent-skills.sources."codex-commands".idPrefix = "codex";
  programs.agent-skills.sources."pi-commands".path = ai-prompts;
  programs.agent-skills.sources."pi-commands".subdir = "pi/skills";
  programs.agent-skills.sources."pi-commands".filter.maxDepth = 1;
  programs.agent-skills.sources."pi-commands".idPrefix = "pi";

  # Installed skill metadata consumes catalog context even when its body is not loaded. Keep broad
  # sources selective; measure the emitted catalog for each client rather than the source inventory.
  # Before pruning, check the analysis window, source freshness, and subagent coverage. A missing
  # invocation record is not proof of no use, including bodies read without a Skill tool call.
  programs.agent-skills.skills.enableAll = [
    "custom"
    "paredit-cli"
    "aitools"
  ];

  # An unknown entry fails evaluation rather than being skipped, so this list cannot rot silently.
  programs.agent-skills.skills.enable = [
    "yomiyasu"
  ];

  # Codex searches nested skills; the other agents receive the shared flat command entries.
  programs.agent-skills.skills.explicit =
    let
      names = shared.commandNames ai-prompts;
    in
    lib.genAttrs names (name: {
      from = "pi-commands";
      path = name;
      agents = [
        "pi"
        "antigravity"
        "dsh"
      ];
    })
    // lib.listToAttrs (
      map (name: {
        name = "codex/${name}";
        value = {
          from = "codex-commands";
          path = name;
          agents = [ "codex" ];
        };
      }) names
    );

  programs.agent-skills.targets.antigravity = {
    enable = true;
    structure = "copy-tree";
  };
  programs.agent-skills.targets.claude.enable = true;
  programs.agent-skills.targets.codex = {
    enable = true;
    dest = codexSkillsDest;
  };
  programs.agent-skills.targets.dsh = {
    enable = true;
    structure = "link";
    dest = ".dsh/skills";
  };
  # pi is installed only on darwin (home-manager/ai-tools/pi).
  programs.agent-skills.targets.pi.enable = isDarwin;
  # One-shot migration. The sync refuses a non-empty destination without its marker, and Codex's
  # skills directory used to be filled by home-manager links into the store. Adopt it only when every
  # file is such a link (or under Codex's own .system): anything else is hand-placed work that the
  # sync's --delete would remove. The marker fields follow has_valid_marker in agent-skills-nix
  # scripts/sync.sh at the locked rev. Remove this entry once every host has been activated.
  home.activation.adoptCodexSkills = lib.hm.dag.entryBetween [ "agent-skills" ] [ "writeBoundary" ] ''
    codex_skills="''${CODEX_HOME:-$HOME/.config/codex}/skills"
    codex_marker="$codex_skills/.agent-skills-managed.json"
    if [ -d "$codex_skills" ] && [ ! -e "$codex_marker" ] && [ -z "''${DRY_RUN:-}" ]; then
      foreign="$(${pkgs.findutils}/bin/find "$codex_skills" -mindepth 1 -path "$codex_skills/.system" -prune -o ! -type d ! -lname '/nix/store/*' -print -quit)"
      if [ -z "$foreign" ]; then
        ${pkgs.jq}/bin/jq -n --arg bundle "${config.programs.agent-skills.targetBundlePaths.codex}" \
          '{schemaVersion: 1, managedBy: "agent-skills-nix", mode: "global", bundle: $bundle, target: "codex", structure: "symlink-tree"}' \
          > "$codex_marker"
      else
        echo "adoptCodexSkills: not adopting $codex_skills; unmanaged entry: $foreign" >&2
      fi
    fi
  '';
}
