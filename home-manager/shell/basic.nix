{ pkgs, ... }:
{
  imports = [
    ./bat
    ./bottom
    ./direnv
    ./eza
    ./fd
    ./fish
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
    dasel
    unixtools.watch
    nix-output-monitor
  ];
}
