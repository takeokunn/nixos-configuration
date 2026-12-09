{ config, lib, ... }:
let
  palette = config.lib.stylix.colors;
  design = import ../../../shared/design.nix config.stylix.fonts;
  inherit (design)
    font
    size
    radius
    role
    group
    alpha
    shadow
    ;
  pt = n: "${toString n}pt";
  px = n: "${toString n}px";
  colors = palette.withHashtag;
  rgba =
    base: alpha:
    "rgba(${palette."${base}-rgb-r"}, ${palette."${base}-rgb-g"}, ${palette."${base}-rgb-b"}, ${alpha})";

  glyph' =
    attrs: points: icon:
    "<span font_family='${font.icons}' size='${pt points}'${attrs}>${icon}</span>";
  glyph = glyph' "";
  # Pango's foreground overrides the CSS colour, so a glyph coloured here keeps its colour in every
  # state; states recolour it through their own format-<state>.
  tinted = color: glyph' " foreground='${colors.${color}}'";
  # A rail chip: the glyph on top in the given colour, a short value under it.
  chip =
    color: icon: value:
    "${tinted color size.title icon}\n<span size='${pt size.caption}'>${value}</span>";
  clockLine =
    family: color: points: weight: text:
    "<span font_family='${family}' font_features='${font.figures}' foreground='${colors.${color}}' size='${pt points}' weight='${weight}'>${text}</span>";
in
{
  programs.waybar.enable = true;
  programs.waybar.systemd.enable = true;
  # Stylix supplies the font and @define-color only; the style below keeps the layout.
  stylix.targets.waybar = {
    enable = true;
    addCss = false;
    font = "sansSerif";
  };

  programs.waybar.settings = {
    mainBar = {
      layer = "top";
      position = "left";
      width = 64;
      margin-top = 10;
      margin-bottom = 10;
      margin-left = 10;
      spacing = 6;

      modules-left = [ "niri/workspaces" ];
      modules-center = [ "clock" ];
      modules-right = [
        "group/system"
        "group/connection"
        "battery"
        "group/tray-drawer"
        "custom/power"
      ];

      # Each group is one bracket: a fill in its group colour behind its chips.
      "group/system" = {
        orientation = "inherit";
        modules = [
          "cpu"
          "memory"
        ];
      };

      "group/connection" = {
        orientation = "inherit";
        modules = [
          "network"
          "wireplumber"
        ];
      };

      "niri/workspaces" = {
        format = "{value}";
        on-click = "activate";
      };

      clock = {
        # One argument (the time) is formatted, so every placeholder names it by index.
        format = lib.concatStringsSep "\n" [
          (clockLine font.sans role.text size.clock "800" "{0:%H}")
          (clockLine font.sans group.clock size.clock "800" "{0:%M}")
          (clockLine font.sans role.muted size.caption "normal" "{0:%m.%d}")
          (clockLine font.sans role.muted size.caption "normal" "{0:L%a}")
        ];
        locale = "en_US.UTF-8";
        justify = "center";
        tooltip-format = "<tt><small>{calendar}</small></tt>";
        calendar = {
          mode = "year";
          mode-mon-col = 3;
          format = {
            months = "<span color='${colors.${role.text}}'><b>{}</b></span>";
            days = "<span color='${colors.${role.text}}'>{}</span>";
            weekdays = "<span color='${colors.${role.muted}}'><b>{}</b></span>";
            today = "<span background='${colors.${group.clock}}' color='${colors.${role.ground}}'><b> {} </b></span>";
          };
        };
      };

      cpu = {
        interval = 5;
        format = chip group.system "󰍛" "{usage}%";
        format-warning = chip role.warn "󰍛" "{usage}%";
        format-critical = chip role.danger "󰍛" "{usage}%";
        justify = "center";
        states = {
          warning = 70;
          critical = 90;
        };
        tooltip-format = "CPU: {usage}%\nLoad: {load}";
      };

      memory = {
        interval = 10;
        format = chip group.system "󰘚" "{used:0.1f}G";
        # waybar picks format-<state> over the toggled format-alt, so a state shows the used size.
        format-alt = chip group.system "󰘚" "{percentage}%";
        format-warning = chip role.warn "󰘚" "{used:0.1f}G";
        format-critical = chip role.danger "󰘚" "{used:0.1f}G";
        justify = "center";
        states = {
          warning = 70;
          critical = 90;
        };
        tooltip-format = "RAM: {used:0.1f}G/{total:0.1f}G ({percentage}%)\nSwap: {swapUsed:0.1f}G/{swapTotal:0.1f}G ({swapPercentage}%)";
      };

      network = {
        format-wifi = tinted group.network size.title "󰖩";
        format-ethernet = tinted group.network size.title "󰈀";
        format-disconnected = tinted role.danger size.title "󰖪";
        justify = "center";
        tooltip-format = "{ifname}: {ipaddr}/{cidr}";
        tooltip-format-wifi = "{essid} {signalStrength}%\n{ifname}: {ipaddr}/{cidr}";
        on-click = "networkmanager_dmenu";
        on-click-right = "kitty --class bluetui -e bluetui";
      };

      wireplumber = {
        format = chip group.network "{icon}" "{volume}";
        format-muted = chip group.network "󰝟" "{volume}";
        format-icons = [
          "󰕿"
          "󰖀"
          "󰕾"
        ];
        justify = "center";
        on-click = "pavucontrol";
      };

      battery = {
        states = {
          warning = 30;
          critical = 15;
        };
        # waybar picks format-<status> over format-<state>, so charging stays info at any level.
        format = chip group.power "{icon}" "{capacity}%";
        format-warning = chip role.warn "{icon}" "{capacity}%";
        format-critical = chip role.danger "{icon}" "{capacity}%";
        format-charging = chip role.info "󰂄" "{capacity}%";
        format-plugged = chip group.power "󰚥" "{capacity}%";
        format-icons = [
          "󰁺"
          "󰁻"
          "󰁼"
          "󰁽"
          "󰁾"
          "󰁿"
          "󰂀"
          "󰂁"
          "󰂂"
          "󰁹"
        ];
        justify = "center";
      };

      "group/tray-drawer" = {
        orientation = "inherit";
        drawer = {
          transition-duration = 300;
          transition-left-to-right = false;
        };
        modules = [
          "custom/tray-handle"
          "tray"
        ];
      };

      "custom/tray-handle" = {
        format = glyph size.subtitle "󰅃";
        tooltip = false;
      };

      tray = {
        spacing = 10;
      };

      "custom/power" = {
        format = glyph size.title "󰐥";
        tooltip = false;
        # The menu itself comes with the power-menu script.
        on-click = "power-menu";
      };
    };
  };

  programs.waybar.style = ''
    * {
      min-height: 0;
      transition: all 0.2s ease;
    }

    window#waybar {
      background-color: ${rgba role.ground alpha.bar};
      color: ${colors.${role.text}};
      border-radius: ${px radius.rail};
      border: 1px solid ${rgba role.text alpha.hairline};
    }

    .modules-left {
      padding-top: 10px;
    }

    .modules-right {
      padding-bottom: 10px;
    }

    /* Brackets: each group sits on a fill of its group colour, as on sketchybar. */
    #workspaces,
    #clock,
    #system,
    #connection,
    #battery {
      margin: 0 8px;
      border-radius: ${px radius.chip};
    }

    #workspaces {
      margin: 0 6px;
      padding: 3px 0;
      background-color: ${rgba group.workspaces alpha.bracket};
    }

    #clock {
      background-color: ${rgba group.clock alpha.bracket};
    }

    #system {
      background-color: ${rgba group.system alpha.bracket};
    }

    #connection {
      background-color: ${rgba group.network alpha.bracket};
    }

    #battery {
      background-color: ${rgba group.power alpha.bracket};
    }

    #workspaces button {
      min-width: 42px;
      min-height: 36px;
      padding: 0;
      margin: 3px 4px;
      border: none;
      border-radius: ${px radius.button};
      background-image: none;
      box-shadow: none;
      font-family: "${font.sans}";
      font-feature-settings: "${font.figures}";
      font-size: ${pt size.label};
      font-weight: 600;
    }

    /* waybar packs the label at the start of the button, so it centers only at full width. */
    #workspaces button label {
      min-width: 42px;
    }

    /* Only the active workspace carries colour; the others read text, or muted when empty.
       waybar's niri/workspaces sets .empty on a workspace with no window. */
    #workspaces button {
      color: ${colors.${role.text}};
      background-color: transparent;
    }

    #workspaces button.empty {
      color: ${colors.${role.muted}};
    }

    #workspaces button:hover {
      background-color: ${rgba role.text alpha.hover};
    }

    #workspaces button.active {
      color: ${colors.${role.ground}};
      background-color: ${colors.${group.workspaces}};
      font-weight: 800;
    }

    #workspaces button.urgent {
      color: ${colors.${role.danger}};
      background-color: ${rgba role.danger "0.18"};
    }

    #clock {
      padding: 8px 0;
    }

    #cpu,
    #memory,
    #network,
    #wireplumber,
    #battery,
    #custom-tray-handle {
      min-width: 46px;
      padding: 6px 0;
      border-radius: ${px radius.chip};
    }

    #custom-tray-handle {
      margin: 0 8px;
    }

    /* Glyphs take their group colour, or a state colour, from the format; values read text. */
    #cpu,
    #memory,
    #network,
    #wireplumber,
    #battery {
      color: ${colors.${role.text}};
    }

    #cpu.critical,
    #memory.critical,
    #battery.critical {
      animation: pulse 1.5s ease-in-out infinite;
    }

    #custom-tray-handle {
      padding: 4px 0;
      color: ${colors.${role.accent}};
      background-color: ${rgba role.accent alpha.soft};
    }

    #tray {
      padding: 4px 0;
    }

    #tray > .passive {
      -gtk-icon-effect: dim;
    }

    #tray > .needs-attention {
      -gtk-icon-effect: highlight;
    }

    #custom-power {
      min-width: 38px;
      min-height: 38px;
      margin: 4px 12px 0 12px;
      border-radius: 19px;
      color: ${colors.${group.power}};
      background-color: ${rgba role.text alpha.faint};
    }

    #custom-power:hover {
      color: ${colors.${role.danger}};
      background-color: ${rgba role.danger "0.12"};
    }

    @keyframes pulse {
      0% { opacity: 1; }
      50% { opacity: 0.5; }
      100% { opacity: 1; }
    }

    tooltip {
      background-color: ${rgba role.ground "0.96"};
      border: 1px solid ${rgba role.text alpha.hairline};
      border-radius: ${px radius.tooltip};
      box-shadow: ${shadow.popup};
    }

    tooltip label {
      color: ${colors.${role.text}};
    }
  '';
}
