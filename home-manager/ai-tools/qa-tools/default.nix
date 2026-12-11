{ pkgs, ... }:
let
  tools = pkgs.callPackage ./packages.nix { };
in
{
  home.packages = [ tools.findings tools.mermaid ];
  home.file.".local/bin/qa-findings".source = "${tools.findings}/bin/qa-findings";
  home.file.".local/bin/qa-mermaid-check".source = "${tools.mermaid}/bin/qa-mermaid-check";
}
