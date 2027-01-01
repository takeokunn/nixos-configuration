{ inputs }:
let
  inherit (inputs)
    nix-darwin
    home-manager
    nixpkgs
    mac-app-util
    emacs-overlay
    nur-packages
    ;

  username = "take";
  system = "aarch64-darwin";

  editorOverlay = import ../../home-manager/editor/overlay.nix { inherit emacs-overlay; };
  shellOverlay = import ../../home-manager/shell/overlay.nix;
  sketchybarOverlay = import ../../home-manager/mac/sketchybar/overlay.nix;

  pkgs = import nixpkgs {
    inherit system;
    config.allowUnfree = true;
    overlays = editorOverlay ++ shellOverlay ++ sketchybarOverlay;
  };

  inherit (import ../../home-manager/editor/emacs-package.nix { inherit pkgs nur-packages; })
    nurPkgs
    emacsLib
    ;
in
nix-darwin.lib.darwinSystem {
  inherit pkgs;
  inherit (nixpkgs) lib;
  specialArgs = {
    inherit
      inputs
      username
      pkgs
      emacsLib
      nurPkgs
      ;
  };
  modules = [
    ../../nix-darwin
    inputs.stylix.darwinModules.stylix
    mac-app-util.darwinModules.default
    home-manager.darwinModules.home-manager
    (import ../home-manager.nix { inherit inputs system username; })
    {
      home-manager.sharedModules = [ mac-app-util.homeManagerModules.default ];
      home-manager.users.${username} =
        { config, lib, ... }:
        let
          nshellModel = import ../../home-manager/ai-tools/gbrain/ollama-model.nix { inherit lib pkgs; } {
            name = "qwen3";
            manifest = inputs.ollama-nshell;
          };
          gpg = config.programs.gpg;
          certificates = map (entry: entry.source) gpg.publicKeys;
          authenticationFingerprint = "C848EC0E0A5B9983E0683A994093E9D3DC9F47E6";
          signingFingerprint = "0AA8DCCD59C819AC6209A42D058A3ABDC7B48BD3";
          exportPublicKey =
            name: fingerprint:
            pkgs.runCommand "git-ssh-${name}-public" { nativeBuildInputs = [ gpg.package ]; } ''
              GNUPGHOME="$(mktemp -d)"
              export GNUPGHOME
              gpg --batch --no-autostart --quiet --import ${lib.escapeShellArgs certificates}
              gpg --batch --no-autostart --export-ssh-key '${fingerprint}!' > "$out"
              test -s "$out"
            '';
          signingKey = exportPublicKey "signing" signingFingerprint;
          authenticationKey = exportPublicKey "authentication" authenticationFingerprint;
        in
        {
          home.file = nshellModel.files // {
            ".zlogin".text = ''
              if [[ -o interactive && -t 0 && -t 1 && -z ''${ZSH_EXECUTION_STRING+x} && -x /run/current-system/sw/bin/nshell ]]; then
                export NSHELL_VI_MODE=''${NSHELL_VI_MODE:-1}
                exec /run/current-system/sw/bin/nshell
              fi
            '';
          };
          xdg.configFile."nshell/conf.d/ollama.lisp".text = ''
            (ai-provider :ollama :model "${nshellModel.ollamaName}" :host "http://127.0.0.1:${toString config.services.ollama.port}")
          '';
          programs.gpg.package = pkgs.gnupg_25_experimental;
          programs.git.signing.key = lib.mkForce (toString signingKey);
          programs.ssh.settings."Match originalhost github.com host github.com user git" = {
            identitiesOnly = true;
            identityFile = toString authenticationKey;
            pubkeyAcceptedAlgorithms = "rsa-sha2-512,rsa-sha2-256";
          };
        };
    }
  ];
}
