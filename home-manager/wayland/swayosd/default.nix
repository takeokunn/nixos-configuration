{ config, pkgs, ... }:
let
  inherit (import ../../../shared/design.nix config.stylix.fonts) radius;
  colors = config.lib.stylix.colors.withHashtag;
in
{
  services.swayosd.enable = true;
  services.swayosd.topMargin = 0.95;
  # swayosd gives volume and brightness no CSS class of their own; mute only makes the
  # progress bar insensitive. The shadow comes from niri's layer-rule.
  services.swayosd.stylePath = pkgs.writeText "swayosd-style.css" ''
    window#osd {
      min-width: 340px;
      min-height: 50px;
      background: alpha(${colors.base00}, 0.92);
      border-radius: ${toString radius.osd}px;
      border: 1px solid alpha(${colors.base05}, 0.08);
    }

    #container {
      margin: 0 18px;
    }

    image, label {
      color: ${colors.base05};
    }

    progressbar,
    progressbar trough {
      min-height: 8px;
      border-radius: ${toString radius.track}px;
      border: none;
    }

    progressbar trough {
      background: alpha(${colors.base05}, 0.1);
    }

    progressbar progress {
      min-height: 8px;
      border-radius: ${toString radius.track}px;
      border: none;
      background-image: none;
      background-color: ${colors.base0F};
    }

    progressbar:disabled progress {
      background-image: none;
      background-color: alpha(${colors.base08}, 0.6);
    }
  '';
}
