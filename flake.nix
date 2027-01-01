{
  description = "takeokunn's nix configuration";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    nixpkgs-stable.url = "github:nixos/nixpkgs/nixos-25.11";
    emacs-overlay.url = "github:nix-community/emacs-overlay";
    emacs-overlay.inputs.nixpkgs.follows = "nixpkgs";
    emacs-overlay.inputs.nixpkgs-stable.follows = "nixpkgs-stable";
    org-babel.url = "github:emacs-twist/org-babel";
    home-manager.url = "github:nix-community/home-manager";
    home-manager.inputs.nixpkgs.follows = "nixpkgs";
    nixos-hardware.url = "github:NixOS/nixos-hardware";
    lanzaboote.url = "github:nix-community/lanzaboote/v1.2.0";
    lanzaboote.inputs.nixpkgs.follows = "nixpkgs";
    sops-nix.url = "github:Mic92/sops-nix";
    sops-nix.inputs.nixpkgs.follows = "nixpkgs";
    stylix.url = "github:nix-community/stylix";
    stylix.inputs.nixpkgs.follows = "nixpkgs";
    nix-index-database.url = "github:nix-community/nix-index-database";
    nix-index-database.inputs.nixpkgs.follows = "nixpkgs";
    nix-darwin.url = "github:LnL7/nix-darwin";
    nix-darwin.inputs.nixpkgs.follows = "nixpkgs";
    # Pinned to a specific nixpkgs commit: newer nixpkgs breaks pty permissions here.
    nix-on-droid.url = "github:nix-community/nix-on-droid";
    nix-on-droid.inputs.nixpkgs.url = "github:NixOS/nixpkgs/2bceeb45e516fc6956714014c92ddfdafe4c9da3";
    nix-on-droid.inputs.home-manager.follows = "home-manager";
    flake-parts.url = "github:hercules-ci/flake-parts";
    treefmt-nix.url = "github:numtide/treefmt-nix";
    treefmt-nix.inputs.nixpkgs.follows = "nixpkgs";
    mcp-servers-nix.url = "github:natsukium/mcp-servers-nix";
    mcp-servers-nix.inputs.nixpkgs.follows = "nixpkgs";
    disko.url = "github:nix-community/disko";
    disko.inputs.nixpkgs.follows = "nixpkgs";
    impermanence.url = "github:nix-community/impermanence";
    impermanence.inputs.nixpkgs.follows = "nixpkgs";
    impermanence.inputs.home-manager.follows = "home-manager";
    nixvim.url = "github:nix-community/nixvim/main";
    nixvim.inputs.nixpkgs.follows = "nixpkgs";
    mac-app-util.url = "github:hraban/mac-app-util";
    # SBCL 2.6.4 from its own nixos-26.05 pin fails to start on macOS 27.
    mac-app-util.inputs.nixpkgs.follows = "nixpkgs";
    # llm-agents and cclens skip nixpkgs follows: their binary caches only hold
    # builds against each flake's own pinned nixpkgs.
    llm-agents.url = "github:numtide/llm-agents.nix";
    cclens.url = "github:lambdalisue/cclens";
    agent-skills.url = "github:Kyure-A/agent-skills-nix";
    agent-skills.inputs.nixpkgs.follows = "nixpkgs";
    guard-and-guide.url = "github:kawarimidoll/guard-and-guide";
    guard-and-guide.inputs.nixpkgs.follows = "nixpkgs";
    paredit-cli-skills.url = "github:takeokunn/paredit-cli";
    paredit-cli-skills.flake = false;
    aitools-skills.url = "github:nerima-lisp/aitools";
    aitools-skills.flake = false;
    yomiyasu-skill.url = "github:nanaism/yomiyasu";
    yomiyasu-skill.flake = false;
    ai-prompts.url = "github:takeokunn/ai-prompts/generated";
    ai-prompts.flake = false;
    # bge-m3's registry manifest, which gbrain embeds with (home-manager/ai-tools/gbrain); the
    # lockfile update moves it with the tag, and gbrain re-embeds the brain when it moves.
    ollama-bge-m3.url = "file+https://registry.ollama.ai/v2/library/bge-m3/manifests/latest";
    ollama-bge-m3.flake = false;
    ollama-qwen4.url = "file+https://registry.ollama.ai/v2/library/qwen4/manifests/35b-a3b";
    ollama-qwen4.flake = false;
    ollama-nshell.url = "file+https://registry.ollama.ai/v2/library/qwen3/manifests/4b-instruct";
    ollama-nshell.flake = false;
    nixpkgs-ollama.url = "github:NixOS/nixpkgs/cb0131dc64ec55c8aeb05a85e8d153c1cae41b49";
    nur-packages.url = "github:takeokunn/nur-packages";
    nur-packages.inputs.nixpkgs.follows = "nixpkgs";
    git-bulk-clean.url = "github:takeokunn/git-bulk-clean/v0.6.1";
    git-bulk-clean.inputs.nixpkgs.follows = "nixpkgs";
    nshell.follows = "nur-packages/nshell";
  };

  outputs =
    {
      flake-parts,
      treefmt-nix,
      ...
    }@inputs:

    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "aarch64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ];

      imports = [
        treefmt-nix.flakeModule
        {
          perSystem =
            {
              lib,
              system,
              pkgs,
              inputs',
              ...
            }:
            lib.mkIf (system != "aarch64-linux") {
              checks.ghq-jj = pkgs.callPackage ./home-manager/shell/nshell/tests {
                nshell = inputs'.nshell.packages.default;
              };
            };
        }
      ];

      flake.darwinConfigurations.M4-Max = import ./hosts/M4-Max { inherit inputs; };
      flake.nixosConfigurations.X13Gen2 = import ./hosts/X13Gen2 { inherit inputs; };
      flake.nixOnDroidConfigurations.OPPO-A79 = import ./hosts/OPPO-A79 { inherit inputs; };

      # Category bundles auto-import nur; consumers must NOT set
      # _module.args.nurPkgs themselves.
      flake.homeManagerModules =
        let
          nur =
            { pkgs, ... }:
            {
              _module.args.nurPkgs = import inputs.nur-packages {
                inherit pkgs;
                aitoolsPackage =
                  inputs.nur-packages.legacyPackages.${pkgs.stdenv.hostPlatform.system}.aitools or null;
              };
            };

          # Requires the agent-skills home module
          # (inputs.agent-skills.homeManagerModules.default) alongside this.
          ai-tools =
            { pkgs, ... }:
            {
              imports = [
                nur
                ./home-manager/ai-tools
              ];
              # per-user pkgs only; useGlobalPkgs consumers must add these overlays at the system level.
              nixpkgs.overlays = [ inputs.mcp-servers-nix.overlays.default ];
              _module.args = {
                llmAgentsPkgs = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system};
                cclensPkg = inputs.cclens.packages.${pkgs.stdenv.hostPlatform.system}.default;
                inherit (inputs)
                  mcp-servers-nix
                  paredit-cli-skills
                  aitools-skills
                  yomiyasu-skill
                  ai-prompts
                  ollama-bge-m3
                  ollama-qwen4
                  nixpkgs-ollama
                  ;
              };
            };
        in
        {
          inherit nur ai-tools;

          fish = ./home-manager/shell/fish; # needs nur
          nshell = {
            imports = [
              inputs.nshell.homeManagerModules.default
              ./home-manager/shell/nshell
            ];
          };
          tmux = ./home-manager/shell/tmux; # needs nur
          bat = ./home-manager/shell/bat; # needs nur
          bottom = ./home-manager/shell/bottom;
          direnv = ./home-manager/shell/direnv;
          eza = ./home-manager/shell/eza;
          fd = ./home-manager/shell/fd;
          fzf = ./home-manager/shell/fzf;
          jq = ./home-manager/shell/jq;
          man = ./home-manager/shell/man;
          readline = ./home-manager/shell/readline;
          ripgrep = ./home-manager/shell/ripgrep;
          zoxide = ./home-manager/shell/zoxide;
          kitty = ./home-manager/shell/kitty;
          wget = ./home-manager/shell/wget;

          git = ./home-manager/vcs/git;
          gh = ./home-manager/vcs/gh;
          tig = ./home-manager/vcs/tig; # needs nur
          git-hooks = ./home-manager/vcs/modules/git-hooks;

          gnupg = ./home-manager/security/gnupg;
          gpg-agent = ./home-manager/security/gpg-agent;
          ssh = ./home-manager/security/ssh;
          password-store = ./home-manager/security/password-store;
          gitleaks = ./home-manager/security/modules/gitleaks;

          cargo = ./home-manager/development/cargo;
          doggo = ./home-manager/development/doggo;
          pandoc = ./home-manager/development/pandoc;

          # `nixvim` requires inputs.nixvim.homeModules.nixvim + nur.
          nixvim = ./home-manager/editor/nixvim;
          vim = ./home-manager/editor/vim;
          editorconfig = ./home-manager/editor/editorconfig;

          shell = {
            imports = [
              nur
              inputs.nshell.homeManagerModules.default
              ./home-manager/shell/basic.nix
              ./home-manager/shell/advanced.nix
            ];
          };
          vcs = {
            imports = [
              nur
              ./home-manager/security/modules/gitleaks
              ./home-manager/vcs/basic.nix
              ./home-manager/vcs/advanced.nix
            ];
          };
          editor = {
            imports = [
              nur
              ./home-manager/editor/basic.nix
            ];
          };
          development = {
            imports = [
              nur
              ./home-manager/development/basic.nix
              ./home-manager/development/advanced.nix
            ];
          };
          security = {
            imports = [
              nur
              ./home-manager/security/basic.nix
              ./home-manager/security/advanced.nix
            ];
          };
        };

      perSystem =
        { pkgs, inputs', ... }:
        {
          checks.ai-hooks = pkgs.callPackage ./home-manager/ai-tools/ai-prompts/hooks/tests {
            guardAndGuide = inputs'.guard-and-guide.packages.default;
            nshell = inputs'.nshell.packages.default;
          };
          checks.gh-secret-guard = pkgs.callPackage ./home-manager/vcs/gh/tests { };
          checks.ai-prompts =
            let
              extractHostMcp =
                hostCfg:
                let
                  inherit (hostCfg.pkgs.stdenv.hostPlatform) isDarwin system;
                  hm = hostCfg.config.home-manager.users.take;
                  claudeManaged = import ./shared/claude-code-managed-settings.nix {
                    inherit (hostCfg.pkgs) lib;
                    inherit (hostCfg) pkgs;
                    guardAndGuide = inputs.guard-and-guide.packages.${system}.default;
                    inherit (hm.home) homeDirectory;
                  };
                in
                {
                  inherit isDarwin;
                  preferXdg = hm.home.preferXdgDirectories;
                  codexHome = "${hm.xdg.configHome}/codex";
                  activationNames = builtins.map (name: builtins.seq hm.home.activation.${name}.data name) (
                    builtins.attrNames hm.home.activation
                  );
                  claude = {
                    mcpServers = hm.programs.claude-code.mcpServers;
                    permissions = claudeManaged.permissions;
                  };
                  codex = {
                    mcpServers = hm.programs.codex.settings.mcp_servers or { };
                    launchdProgramArgs =
                      if isDarwin then
                        (hm.launchd.agents.codex-home-env or { }).config.ProgramArguments or null
                      else
                        null;
                  };
                  antigravity = {
                    enable = hm.programs.antigravity-cli.enable;
                    mutableSettings = hm.programs.antigravity-cli.mutableSettings;
                    mcpServers = hm.programs.antigravity-cli.mcpServers;
                    permissions = hm.programs.antigravity-cli.permissions;
                  };
                };
            in
            pkgs.callPackage ./home-manager/ai-tools/ai-prompts/tests {
              inherit (inputs) ai-prompts;
              mcpSpecJson = builtins.unsafeDiscardStringContext (
                builtins.toJSON {
                  darwin = extractHostMcp inputs.self.darwinConfigurations.M4-Max;
                  linux = extractHostMcp inputs.self.nixosConfigurations.X13Gen2;
                }
              );
            };
          checks.cpuslot = pkgs.callPackage ./home-manager/ai-tools/cpuslot/tests { };
          checks.open-design = pkgs.callPackage ./home-manager/ai-tools/open-design/tests { };
          checks.qa-tools = pkgs.callPackage ./home-manager/ai-tools/qa-tools/tests { };
          # nix flake check does not evaluate darwinConfigurations, so an evaluation error in M4-Max
          # passed the gate. Discarding the context keeps the check from building the system.
          checks.M4-Max-eval = pkgs.writeText "M4-Max-eval" (
            builtins.unsafeDiscardStringContext inputs.self.darwinConfigurations.M4-Max.system.drvPath
          );

          treefmt.projectRootFile = "flake.nix";
          # sops writes these files in its own layout on every edit; yamlfmt would rewrite them back.
          treefmt.settings.global.excludes = [ "secrets/*" ];
          treefmt.programs.actionlint.enable = true;
          treefmt.programs.nixfmt.enable = true;
          treefmt.programs.taplo.enable = true;
          treefmt.programs.yamlfmt.enable = true;
          treefmt.programs.fish_indent.enable = true;
          treefmt.programs.stylua.enable = true;
          treefmt.programs.shfmt.enable = true;

          devShells.default = pkgs.mkShell {
            packages = [ (import ./shared/nixd.nix pkgs) ];
          };
        };
    };
}
