# Stylix hands each target its accent as base0D (blue), and some take pink (base0E) or yellow
# (base0A) for highlights. Desktop chrome has one accent, Dracula purple (base0F), so these targets
# get base0F in those slots. The palette itself is untouched: ANSI blue, syntax highlighting and
# every other target keep their colours.
{ config, lib, ... }:
let
  palette = config.lib.stylix.colors;
  # A target's colors.override is merged into the palette with recursiveUpdate, which keeps the
  # derived keys (base0D-hex, -rgb-*, withHashtag, blue) of the palette. palette.override would
  # recompute them, but on a scheme that is itself an override result, as Stylix's palette is,
  # base16.nix hands back the earlier withHashtag. A fresh scheme from the 16 slots carries every
  # derived key.
  accentIn = slots: {
    colors.override = config.stylix.base16.mkSchemeAttrs (
      lib.genAttrs (map (n: "base0${n}") (lib.stringToCharacters "0123456789ABCDEF")) (
        slot: palette.${slot}
      )
      // lib.genAttrs slots (_: palette.base0F)
    );
  };
in
{
  stylix.targets = {
    gtk = accentIn [ "base0D" ]; # buttons, entries, selection
    vicinae = accentIn [ "base0D" ];
    fuzzel = accentIn [
      "base0D"
      "base0A"
    ]; # matched letters
    qt = accentIn [
      "base0D"
      "base0E"
    ]; # kvantum toggles and highlight
    hyprlock = accentIn [ "base0A" ]; # check_color while verifying
    yazi = accentIn [
      "base0D"
      "base0E"
    ]; # tabs, modes, hovered row
    mpv = accentIn [
      "base0D"
      "base0E"
    ]; # seekbar, buttons, hover
    zathura = accentIn [ "base0D" ]; # active match, completion
  };
}
