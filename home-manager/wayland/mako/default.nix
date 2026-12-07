{ config, ... }:
let
  inherit (import ../../../shared/design.nix config.stylix.fonts) radius;
  colors = config.lib.stylix.colors.withHashtag;
in
{
  services.mako.enable = true;
  # Stylix sets the font, the base colors and the [urgency=low|critical] sections; extraConfig is
  # written after them, so its criteria below win.
  stylix.targets.mako.enable = true;
  services.mako.settings = {
    width = 356;
    height = 150;
    # niri's layer shadow covers the whole surface, so the gap to the screen edge is a
    # layer-shell margin rather than transparent space inside the surface.
    margin = "0";
    outer-margin = "10";
    padding = "14,16";
    border-size = 1;
    border-radius = radius.notification;

    default-timeout = 5000;
    layer = "overlay";
    anchor = "top-right";
    sort = "-time";
    max-visible = 5;
    icons = true;
    max-icon-size = 40;
    markup = true;
    actions = true;
  };

  services.mako.extraConfig = ''
    # The border alone tells urgency: a hairline, the accent at 45%, or 2px of red.
    [urgency=low]
    border-color=${colors.base05}14
    default-timeout=3000

    [urgency=normal]
    border-color=${colors.base0F}73
    default-timeout=5000

    [urgency=critical]
    border-color=${colors.base08}
    border-size=2
    default-timeout=0
    ignore-timeout=1

    [mode=do-not-disturb]
    invisible=1
  '';
}
