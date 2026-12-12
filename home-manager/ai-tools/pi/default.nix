{
  config,
  lib,
  pkgs,
  llmAgentsPkgs,
  ollama-qwen4,
  nixpkgs-ollama,
  ai-prompts,
  ...
}:
let
  qwen = import ../gbrain/ollama-model.nix { inherit lib pkgs; } {
    name = "qwen4";
    manifest = ollama-qwen4;
  };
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
    ".pi/agent/AGENTS.md".source = "${ai-prompts}/pi/AGENTS.md";
  };
}
