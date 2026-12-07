{ config, lib, ... }:
{
  programs.zathura.enable = true;
  stylix.targets.zathura.enable = true;
  programs.zathura.options = {
    # Stylix's base02 status bar is lighter than the page; sunken keeps it below ground like
    # kitty's tab bar.
    statusbar-bg = lib.mkForce (import ../../../shared/design.nix config.stylix.fonts).sunken;
    # Pages take Stylix's recolor colours (ground and light text) instead of white paper.
    recolor = true;
  };

  xdg.mimeApps.defaultApplications."application/pdf" = [ "org.pwmt.zathura.desktop" ];
}
