{
  config,
  lib,
  pkgs,
  llmAgentsPkgs,
  ollama-qwen4,
  nixpkgs-ollama,
  ...
}:
let
  shared = import ../shared { inherit lib; };
  aiPromptsPath = ../ai-prompts;

  qwen = import ../gbrain/ollama-model.nix { inherit lib pkgs; } {
    name = "qwen4";
    manifest = ollama-qwen4;
  };

  piRuntimeAdapter = ''
    ## pi_runtime_adapter

    The sections below and the skills were written for Claude Code. Apply them in pi with pi's tools.

    - When a prompt names a Claude-only mechanism, carry out its intent with the tools this session exposes instead of treating the name as a literal requirement.
    - If the user's instructions conflict with a skill's instructions, follow the user's instructions.
    - pi runs no hooks: the guardrail hook that hard_rules mentions does not run here, so nothing blocks a forbidden command for you. Apply hard_rules yourself before every command.

    ### Tool mapping

    | Claude Code mechanism | pi equivalent |
    |---|---|
    | Agent tool / sub-agents / subagent_type | None. Do the work yourself and state which independent review or verification did not run. |
    | AskUserQuestion | Ask the user a concise blocking question in the reply and stop. |
    | Skill tool | `read` the skill's SKILL.md from the skills list in the system prompt; the user forces one with `/skill:<name>`. |
    | Bash / run_in_background | `bash`. Start a long process detached, record its pid and log path, and check them before finishing. |
    | Read / Edit / Write | `read`, `edit`, `write`, or an aitools command through `bash`. |
    | WebSearch / WebFetch, Playwright MCP, gbrain MCP | Unavailable. Say which lookup or check could not run; return memory candidates instead of writing memory. |
  '';

  # Claude Code loads the output style separately; pi gets its body appended so replies follow the same rules.
  outputStyleBody =
    (shared.parseFrontmatter (
      builtins.readFile (aiPromptsPath + "/output-styles/explanatory-strict.md")
    )).body;
in
lib.mkIf pkgs.stdenv.hostPlatform.isDarwin {
  home.packages = [ llmAgentsPkgs.pi ];
  services.ollama.package = nixpkgs-ollama.legacyPackages.${pkgs.stdenv.hostPlatform.system}.ollama;

  home.file = qwen.files // {
    ".pi/agent/models.json".text = builtins.toJSON {
      providers.ollama = {
        baseUrl = "http://${config.services.ollama.host}:${toString config.services.ollama.port}/v1";
        api = "openai-completions";
        apiKey = "ollama";
        models = [ { id = qwen.ollamaName; } ];
      };
    };
    ".pi/agent/AGENTS.md".text = ''
      ${piRuntimeAdapter}
      ${builtins.readFile (aiPromptsPath + "/CLAUDE.md")}
      ## output_style

      ${outputStyleBody}
    '';
  };
}
