{ pkgs, ... }:
let
  tools = pkgs.callPackage ./packages.nix { };
in
{
  home.packages = [
    tools.efficiency
    tools.findings
    tools.mermaid
    tools.proseLint
    tools.prShotBox
  ];
}
