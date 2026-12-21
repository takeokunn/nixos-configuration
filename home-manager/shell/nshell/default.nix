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
    })
    (lib.mkIf supported {
      xdg.configFile."nshell/conf.d/".source = ./functions;
      xdg.configFile."nshell/conf.d/".recursive = true;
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
          '' + builtins.readFile ./host-smoke.sh;
        })
      ];
      xdg.configFile."nshell/conf.d/gh-environment.lisp" = lib.mkIf (config.programs.gh.enable && host != null) {
        text = ''
          (multiple-value-bind (token stderr status)
              (uiop:run-program '("gh" "auth" "token") :output :string :error-output :string :ignore-error-status t)
            (declare (ignore stderr))
            (when (zerop status)
              (sb-posix:setenv "NIX_CONFIG"
                               (concatenate 'string "access-tokens = ${lib.removePrefix "https://" host}="
                                            (string-trim '(#\Newline #\Return) token))
                               1)))
        '';
      };
    })
  ];
}
