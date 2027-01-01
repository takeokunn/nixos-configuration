{ config, username, ... }:
let
  nshell = "${config.home-manager.users.${username}.programs.nshell.package}/bin/nshell";
in
{
  programs.zsh = {
    enable = true;
    interactiveShellInit = ''
      if [[ $USER == "${username}" && -t 0 && -t 1 && -z ''${ZSH_EXECUTION_STRING+x} && -x ${nshell} ]]; then
        export NSHELL_VI_MODE=''${NSHELL_VI_MODE:-1}
        exec ${nshell}
      fi
    '';
  };
  programs.nix-ld.enable = true;

  # nix-index-database ships a prebuilt index, so the command-not-found handler works without channels.
  programs.nix-index-database.comma.enable = true;
}
