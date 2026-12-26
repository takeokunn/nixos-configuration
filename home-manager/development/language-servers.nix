{ pkgs, ... }:
{
  home.packages = with pkgs; [
    gopls
    typescript-language-server
    rust-analyzer
    (import ../../shared/nixd.nix pkgs)
    bash-language-server
  ];
}
