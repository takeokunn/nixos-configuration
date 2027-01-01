{ pkgs, ... }:
{
  imports = [
    ./bat
    ./bottom
    ./direnv
    ./eza
    ./fd
    ./fzf
    ./jq
    ./man
    ./nshell
    ./readline
    ./ripgrep
    ./tmux
    ./wget
    ./zoxide
  ];

  programs.bash.enable = true;

  home.packages = with pkgs; [
    unixtools.watch
    nix-output-monitor
  ];
}
