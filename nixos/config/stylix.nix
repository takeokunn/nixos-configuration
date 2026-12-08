{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
let
  inherit (import inputs.nur-packages { inherit pkgs; }) dracula-wallpaper;
  palette = config.lib.stylix.colors;
in
{
  stylix = import ../../shared/stylix.nix { inherit pkgs; } // {
    # Shared with the lock and login screens; awww reads the same path as its default wallpaper.
    image = "${dracula-wallpaper}/first-collection/nixos.png";
    cursor = {
      name = "Bibata-Modern-Classic";
      package = pkgs.bibata-cursors;
      size = 24;
    };
    icons = {
      enable = true;
      package = pkgs.dracula-icon-theme;
      dark = "Dracula";
      light = "Dracula";
    };
    # Kept out of shared/stylix.nix: the kitty target turns opacity.terminal into
    # background_opacity, which would make the Mac terminal translucent too.
    opacity = {
      terminal = 0.94;
      popups = 0.95;
    };
    targets.console.enable = true;
    targets.plymouth = {
      enable = true;
      logoAnimated = false;
    };
    # The greeter's buttons and focus take the desktop accent; see shared/stylix-accent.nix for why
    # the whole scheme is rebuilt rather than one slot set.
    targets.regreet.colors.override = config.stylix.base16.mkSchemeAttrs (
      lib.genAttrs (map (n: "base0${n}") (lib.stringToCharacters "0123456789ABCDEF")) (
        slot: palette.${slot}
      )
      // {
        base0D = palette.base0F;
      }
    );
    # Colors the Chrome and Chromium frame through managed policy (replaces the Dracula theme extension).
    targets.chromium.enable = true;
  };
  home-manager.sharedModules = [
    (import ../../shared/stylix-home-targets.nix)
    # Linux only: gtk, qt, fuzzel and the other targets it recolours exist on the desktop alone.
    ../../shared/stylix-accent.nix
  ];
}
