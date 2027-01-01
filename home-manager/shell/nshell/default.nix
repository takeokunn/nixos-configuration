{
  lib,
  pkgs,
  config,
  options,
  ...
}:
let
  credentials = config.programs.git.settings.credential or { };
  host = lib.findFirst (
    name: lib.hasPrefix "https://" name && (credentials.${name}.useHttpPath or false)
  ) null (builtins.attrNames credentials);
  supported = pkgs.stdenv.hostPlatform.system != "aarch64-linux";
in
{
  config = lib.mkMerge [
    {
      assertions = [
        {
          assertion = !supported || options.programs ? nshell;
          message = "The nshell Home Manager module must be imported on supported systems.";
        }
      ];
    }
    (lib.optionalAttrs (options.programs ? nshell) {
      programs.nshell.enable = lib.mkIf supported true;
      programs.nshell.package = lib.mkIf supported (
        pkgs.buildEnv {
          name = "nshell-profile";
          paths = [ options.programs.nshell.package.default ];
          pathsToLink = [
            "/bin"
            "/share/man"
          ];
          passthru.shellPath = "/bin/nshell";
        }
      );
    })
    (lib.mkIf supported {
      home.sessionVariables = {
        COLORTERM = "truecolor";
        LANG = "en_US.UTF-8";
        LC_ALL = "en_US.UTF-8";
      };
      xdg.configFile."nshell/conf.d/".source = ./functions;
      xdg.configFile."nshell/conf.d/".recursive = true;
      xdg.configFile."nshell/conf.d/just-completion.lisp".text =
        builtins.replaceStrings
          [ "@coreutils@" "@just@" ]
          [ (toString pkgs.coreutils) (toString pkgs.just) ]
          (builtins.readFile ./just-completion.lisp);
      home.packages = [
        (pkgs.writeShellApplication {
          name = "nshell-host-smoke";
          runtimeInputs = [
            config.programs.nshell.package
            pkgs.tmux
            pkgs.jq
            pkgs.coreutils
            pkgs.python3
          ];
          text = ''
            export NSHELL_SMOKE_HISTORY_CHECK=${./check-import.py}
            export NSHELL_SMOKE_EMACS_CHECK=${./emacs-smoke.el}
          ''
          + builtins.readFile ./host-smoke.sh;
        })
      ]
      ++ lib.optionals pkgs.stdenv.hostPlatform.isLinux [
        pkgs.wl-clipboard
        pkgs.xclip
      ];
      xdg.configFile."nshell/conf.d/gh-environment.lisp" =
        lib.mkIf (config.programs.gh.enable && host != null)
          {
            text = ''
              (export ,(concatenate 'string "NIX_CONFIG=access-tokens = ${lib.removePrefix "https://" host}="
                                    (string-trim '(#\Newline #\Return)
                                                 (uiop:run-program '("gh" "auth" "token")
                                                                   :output :string :error-output nil
                                                                   :ignore-error-status t))))
            '';
          };
    })
  ];
}
