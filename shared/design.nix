# Design values shared by the X13Gen2 desktop (bar, launchers, notifications, OSD, lock and login
# screens) and the terminal on every host. Font names and the base sizes come from Stylix, so
# changing Stylix moves every surface; the larger sizes and the radii are fixed steps that every
# surface picks from. Colours are named by role, never by slot.
stylixFonts: {
  font = {
    sans = stylixFonts.sansSerif.name;
    mono = stylixFonts.monospace.name;
    # Tabular figures for clocks and workspace numbers: the digits keep one width, so a clock does
    # not shift as it ticks, and Geist keeps its plain zero (Geist Mono's is slashed).
    figures = "tnum";
    icons = "Symbols Nerd Font";
  };

  # Point sizes, smallest first.
  size = {
    caption = stylixFonts.sizes.desktop - 1; # values under rail icons, the rail clock's date
    body = stylixFonts.sizes.desktop; # bar text, OSD, tooltips
    popup = stylixFonts.sizes.popups; # launchers, notifications
    label = stylixFonts.sizes.terminal; # workspace numbers
    subtitle = 14; # tray handle, lock screen hint and track
    title = 16; # rail icons, secondary lines on the lock and login screens
    clock = 24; # rail clock
    heading = 30; # date on the lock screen
    loginClock = 120;
    lockClock = 200;
  };

  # Dates on the lock and login screens.
  date = {
    format = "%A, %B %-d";
    locale = "en_US";
  };

  # Colour roles as base16 slot names. Surfaces other than the bars have one accent; info, ok, warn
  # and danger only while that state holds.
  role = {
    ground = "base00";
    surface = "base01";
    raised = "base02";
    faint = "base03"; # decoration only: about 3:1 on ground, too low for text
    muted = "base04";
    text = "base05";
    accent = "base0F";
    info = "base0C"; # charging only
    ok = "base0B";
    warn = "base09";
    danger = "base08";
  };

  # Item groups on the waybar rail and sketchybar, as base16 slot names: idle icons and group
  # fills take their group's colour. Orange and red stay free for warn and danger.
  group = {
    workspaces = "base0F";
    system = "base0E"; # cpu, memory
    network = "base0C"; # network, volume
    power = "base0B"; # battery and power items
    clock = "base0A";
  };

  # Alphas laid over ground, smallest first.
  alpha = {
    faint = "0.04"; # idle buttons, on text
    hairline = "0.08"; # every border, on text
    hover = "0.10"; # on text
    bracket = "0.10"; # bar group fills, on the group colour
    soft = "0.14"; # tinted chips and selected rows, on accent or a state colour
    selection = "0.22"; # text selection and selected launcher rows, on accent
    ring = "0.45"; # normal notification border, on accent
    bar = "0.80"; # sketchybar and waybar rail backgrounds, on ground
  };

  # Border widths: hairline by default, focus for focus rings, inputs and critical notifications.
  border = {
    hairline = 1;
    focus = 2;
  };

  # Windows keep niri's own shadow; layer surfaces and popups use this one.
  shadow.popup = "0 12px 32px rgba(0, 0, 0, 0.45)";

  # Two steps below ground, outside the palette. backdrop sits behind the lock screen and the
  # overview; sunken under sidebars, tab bars and status bars.
  backdrop = "#14151c";
  sunken = "#232430";

  # Corner radii in pixels: four steps plus pills. The surface names stay as aliases of a step.
  radius = rec {
    xs = 6;
    sm = 10;
    md = 14;
    lg = 20;
    track = xs; # OSD progress bar; GTK clamps it to half the bar's 8px height
    button = sm; # rail workspace buttons
    chip = sm; # rail status chips
    notification = md;
    tooltip = md;
    window = md; # windows
    rail = lg;
    launcher = lg;
    osd = 25; # pill: half the OSD band's 50px height
  };
}
