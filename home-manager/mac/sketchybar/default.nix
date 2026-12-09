{
  config,
  lib,
  pkgs,
  ...
}:
let
  palette = config.lib.stylix.colors;
  font = config.stylix.fonts.monospace.name;
  design = import ../../../shared/design.nix config.stylix.fonts;
  # sketchybar colours are 0xAARRGGBB; this turns a 0-1 alpha string into its two hex digits.
  alphaHex =
    a:
    lib.toLower (
      lib.fixedWidthString 2 "0" (lib.toHexString (builtins.floor (builtins.fromJSON a * 255 + 0.5)))
    );
  groupColor = name: "0xff${palette.${design.group.${name}}}";
  groupFill = name: "0x${alphaHex design.alpha.bracket}${palette.${design.group.${name}}}";
  colors = {
    background = "0xff${palette.base00}";
    backgroundTransparent = "0x${alphaHex design.alpha.bar}${palette.base00}";
    foreground = "0xff${palette.base05}";
    comment = "0xff${palette.base03}";
    muted = "0xff${palette.base04}";
    # base05 at 8%: the bar's hairline border.
    hairline = "0x14${palette.base05}";
    cyan = "0xff${palette.base0C}";
    green = "0xff${palette.base0B}";
    orange = "0xff${palette.base09}";
    red = "0xff${palette.base08}";
    workspaces = groupColor "workspaces";
    system = groupColor "system";
    network = groupColor "network";
    power = groupColor "power";
    clock = groupColor "clock";
    workspacesFill = groupFill "workspaces";
    systemFill = groupFill "system";
    networkFill = groupFill "network";
    powerFill = groupFill "power";
    clockFill = groupFill "clock";
    transparent = "0x00000000";
  };

  # 各space itemが自分自身の状態のみを更新（イベント駆動 + ポーリング両対応）
  aerospacePlugin = pkgs.writeShellScript "aerospace.sh" ''
    AEROSPACE="/run/current-system/sw/bin/aerospace"

    SID=$(echo "$NAME" | sed 's/space\.//')

    # フォーカス中のワークスペースを取得（イベント時は環境変数、ポーリング時はコマンド実行）
    if [ -n "$FOCUSED_WORKSPACE" ]; then
      FOCUSED="$FOCUSED_WORKSPACE"
    else
      FOCUSED=$("$AEROSPACE" list-workspaces --focused 2>/dev/null || echo "1")
    fi

    if [ "$SID" = "$FOCUSED" ]; then
      sketchybar --set "$NAME" \
        background.color=${colors.workspaces} \
        icon.color=${colors.background}
    else
      WINDOWS=$("$AEROSPACE" list-windows --workspace "$SID" 2>/dev/null | wc -l | tr -d ' ')
      if [ "$WINDOWS" -gt 0 ]; then
        sketchybar --set "$NAME" \
          background.color=${colors.transparent} \
          icon.color=${colors.foreground}
      else
        sketchybar --set "$NAME" \
          background.color=${colors.transparent} \
          icon.color=${colors.muted}
      fi
    fi
  '';

  cpuPlugin = pkgs.writeShellScript "cpu.sh" ''
    # Sum of per-process ps %cpu (user+sys) over logical CPUs. ps reports a decayed
    # average, so this lags bursts; `top -l 1` is far slower and its $3 was user-only.
    CPU=$(ps -A -o %cpu | awk -v n="$(sysctl -n hw.logicalcpu)" 'NR>1 {s+=$1} END {v=s/n; if (v>100) v=100; printf "%.0f", v}')
    sketchybar --set "$NAME" label="$CPU%"
  '';

  memoryPlugin = pkgs.writeShellScript "memory.sh" ''
    MEMORY=$(memory_pressure | grep "System-wide memory free percentage:" | awk '{print 100-$5}' | tr -d '%')
    sketchybar --set "$NAME" label="$MEMORY%"
  '';

  volumePlugin = pkgs.writeShellScript "volume.sh" ''
    SETTINGS=$(osascript -e 'get volume settings')
    VOLUME=$(echo "$SETTINGS" | sed -n 's/.*output volume:\([0-9]*\).*/\1/p')
    MUTED=$(echo "$SETTINGS" | sed -n 's/.*output muted:\([a-z]*\).*/\1/p')
    [ -z "$VOLUME" ] && exit 0

    if [ "$MUTED" = "true" ]; then
      ICON="󰖁"
      sketchybar --set "$NAME" icon="$ICON" label="mute"
    else
      if [ "$VOLUME" -ge 70 ]; then
        ICON="󰕾"
      elif [ "$VOLUME" -ge 30 ]; then
        ICON="󰖀"
      else
        ICON="󰕿"
      fi
      sketchybar --set "$NAME" icon="$ICON" label="$VOLUME%"
    fi
  '';

  wifiPlugin = pkgs.writeShellScript "wifi.sh" ''
    SSID=$(ipconfig getsummary en0 2>/dev/null | grep "^  SSID" | awk -F ' : ' '{print $2}')

    if [ -z "$SSID" ]; then
      sketchybar --set "$NAME" icon.color=${colors.red} label="Off"
    else
      sketchybar --set "$NAME" icon.color=${colors.network} label="$SSID"
    fi
  '';

  datePlugin = pkgs.writeShellScript "date.sh" ''
    sketchybar --set "$NAME" label="$(date '+%m/%d %a')"
  '';

  timePlugin = pkgs.writeShellScript "time.sh" ''
    sketchybar --set "$NAME" label="$(date '+%H:%M')"
  '';

  batteryPlugin = pkgs.writeShellScript "power.sh" ''
    BATT=$(pmset -g batt)
    PERCENTAGE=$(echo "$BATT" | grep -Eo "[0-9]+%" | cut -d% -f1)
    CHARGING=$(echo "$BATT" | grep 'AC Power')

    if [ -z "$PERCENTAGE" ]; then
      exit 0
    fi

    case ''${PERCENTAGE} in
      100)        ICON="󰁹" ;;
      9[0-9])     ICON="󰂂" ;;
      8[0-9])     ICON="󰂁" ;;
      7[0-9])     ICON="󰂀" ;;
      6[0-9])     ICON="󰁿" ;;
      5[0-9])     ICON="󰁾" ;;
      4[0-9])     ICON="󰁽" ;;
      3[0-9])     ICON="󰁼" ;;
      2[0-9])     ICON="󰁻" ;;
      1[0-9])     ICON="󰁺" ;;
      *)          ICON="󰂎" ;;
    esac

    # Same steps as the Linux rail: cyan while charging, orange at 30%, red at 15%; otherwise the
    # power group colour, like the other idle icons in that group.
    if [ -n "$CHARGING" ]; then
      ICON="󰂄"
      COLOR="${colors.cyan}"
    elif [ "$PERCENTAGE" -le 15 ]; then
      COLOR="${colors.red}"
    elif [ "$PERCENTAGE" -le 30 ]; then
      COLOR="${colors.orange}"
    else
      COLOR="${colors.power}"
    fi

    sketchybar --set power_icon icon="$ICON" icon.color="$COLOR" \
                --set "$NAME" label="$PERCENTAGE%"
  '';

  frontAppPlugin = pkgs.writeShellScript "front_app.sh" ''
    if [ "$SENDER" = "front_app_switched" ]; then
      sketchybar --set "$NAME" label="$INFO"
    fi
  '';

  # `pmset -g` prints the setter keyword "disablesleep" as "SleepDisabled".
  sleepPreventPlugin = pkgs.writeShellScript "sleep_prevent.sh" ''
    STATE=$(pmset -g | awk '/SleepDisabled/ {print $2}')

    if [ "$STATE" = "1" ]; then
      sketchybar --set "$NAME" icon.color=${colors.orange}
    else
      sketchybar --set "$NAME" icon.color=${colors.muted}
    fi
  '';

  # 43100 is Mediator's local port (127.0.0.1:43100).
  tailscaleServePlugin = pkgs.writeShellScript "tailscale_serve.sh" ''
    TAILSCALE="/run/current-system/sw/bin/tailscale"

    if "$TAILSCALE" serve status 2>/dev/null | grep -q '43100'; then
      sketchybar --set "$NAME" icon.color=${colors.green}
    else
      sketchybar --set "$NAME" icon.color=${colors.muted}
    fi
  '';

  # Needs the NOPASSWD sudoers grant for exactly these two invocations in
  # nix-darwin/config/security.nix: a click_script has no TTY for a password prompt.
  tailscaleServeTogglePlugin = pkgs.writeShellScript "tailscale_serve_toggle.sh" ''
    TAILSCALE="/run/current-system/sw/bin/tailscale"

    if "$TAILSCALE" serve status 2>/dev/null | grep -q '43100'; then
      sudo "$TAILSCALE" serve --https=443 off
    else
      sudo "$TAILSCALE" serve --bg 43100
    fi

    sketchybar --update
  '';

  sketchybarConfig = ''
    #!/bin/bash

    BACKGROUND_TRANSPARENT="${colors.backgroundTransparent}"
    FOREGROUND="${colors.foreground}"
    COMMENT="${colors.comment}"
    MUTED="${colors.muted}"
    HAIRLINE="${colors.hairline}"
    WORKSPACES="${colors.workspaces}"
    SYSTEM="${colors.system}"
    NETWORK="${colors.network}"
    POWER="${colors.power}"
    CLOCK="${colors.clock}"
    WORKSPACES_FILL="${colors.workspacesFill}"
    SYSTEM_FILL="${colors.systemFill}"
    NETWORK_FILL="${colors.networkFill}"
    POWER_FILL="${colors.powerFill}"
    CLOCK_FILL="${colors.clockFill}"
    TRANSPARENT="${colors.transparent}"

    bar=(
      height=40
      color="$BACKGROUND_TRANSPARENT"
      shadow=on
      position=top
      sticky=on
      padding_left=8
      padding_right=8
      margin=8
      corner_radius=14
      border_width=1
      border_color="$HAIRLINE"
      blur_radius=30
      notch_width=200
      y_offset=4
                )
    sketchybar --bar "''${bar[@]}"

    default=(
      icon.font="${font}:Bold:14.0"
      icon.color="$FOREGROUND"
      icon.padding_left=6
      icon.padding_right=4
      label.font="${font}:Bold:12.0"
      label.color="$FOREGROUND"
      label.padding_left=4
      label.padding_right=6
      background.color="$TRANSPARENT"
      background.corner_radius=8
      background.height=28
      background.padding_left=2
      background.padding_right=2
        )
    sketchybar --default "''${default[@]}"

    sketchybar --add event aerospace_workspace_change

    sketchybar --add item apple_logo left \
                --set apple_logo \
                      icon="􀣺" \
                      icon.font="SF Pro:Bold:16.0" \
                      icon.color="$WORKSPACES" \
                      icon.padding_left=8 \
                      icon.padding_right=8 \
                      background.color="$TRANSPARENT" \
                      click_script="sketchybar --update"

    SPACE_ICONS=("1" "2" "3" "4" "5" "6" "7" "8" "9" "10")

    for i in "''${!SPACE_ICONS[@]}"; do
      sid="''${SPACE_ICONS[$i]}"
      # aerospace binds alt-0 to workspace 10, so the label matches the key.
      if [ "$sid" = "10" ]; then
        display_icon="0"
      else
        display_icon="$sid"
      fi

      sketchybar --add item space.$sid left \
                  --set space.$sid \
                        icon="$display_icon" \
                        icon.font="${font}:Bold:12.0" \
                        icon.color="$MUTED" \
                        icon.padding_left=8 \
                        icon.padding_right=8 \
                        background.color="$TRANSPARENT" \
                        background.corner_radius=6 \
                        background.height=24 \
                        click_script="aerospace workspace $sid" \
                        script="${aerospacePlugin}" \
                  --subscribe space.$sid aerospace_workspace_change
    done

    sketchybar --add item front_app left \
                --set front_app \
                      icon.drawing=off \
                      label.font="${font}:Bold:12.0" \
                      label.color="$FOREGROUND" \
                      label.padding_left=12 \
                      script="${frontAppPlugin}" \
                --subscribe front_app front_app_switched

    sketchybar --add item time right \
                --set time \
                      icon="󰥔" \
                      icon.font="${font}:Bold:14.0" \
                      icon.color="$CLOCK" \
                      update_freq=15 \
                      script="${timePlugin}"

    sketchybar --add item date right \
                --set date \
                      icon="󰃭" \
                      icon.font="${font}:Bold:14.0" \
                      icon.color="$CLOCK" \
                      update_freq=60 \
                      script="${datePlugin}"

    sketchybar --add item separator_datetime right \
                --set separator_datetime \
                      icon=│ \
                      icon.color="$COMMENT" \
                      icon.padding_left=4 \
                      icon.padding_right=4 \
                      background.drawing=off

    sketchybar --add item battery right \
                --set battery \
                      update_freq=30 \
                      script="${batteryPlugin}"

    sketchybar --add item power_icon right \
                --set power_icon \
                      icon=󰁹 \
                      icon.font="${font}:Bold:16.0" \
                      icon.color="$POWER" \
                      label.drawing=off

    sketchybar --add item sleep_prevent right \
                --set sleep_prevent \
                      icon=󰅶 \
                      icon.font="${font}:Bold:14.0" \
                      icon.color="$COMMENT" \
                      label.drawing=off \
                      update_freq=5 \
                      script="${sleepPreventPlugin}"

    # Tailscale-serve toggle for Mediator (127.0.0.1:43100). Icon-only, matching
    # sleep_prevent, in the same power_bracket group.
    sketchybar --add item tailscale_serve right \
                --set tailscale_serve \
                      icon=󰛳 \
                      icon.font="${font}:Bold:14.0" \
                      icon.color="$COMMENT" \
                      label.drawing=off \
                      update_freq=5 \
                      script="${tailscaleServePlugin}" \
                      click_script="${tailscaleServeTogglePlugin}"

    sketchybar --add item separator_power right \
                --set separator_power \
                      icon=│ \
                      icon.color="$COMMENT" \
                      icon.padding_left=4 \
                      icon.padding_right=4 \
                      background.drawing=off

    sketchybar --add item volume right \
                --set volume \
                      icon=󰕾 \
                      icon.font="${font}:Bold:14.0" \
                      icon.color="$NETWORK" \
                      update_freq=10 \
                      script="${volumePlugin}" \
                --subscribe volume volume_change

    sketchybar --add item wifi right \
                --set wifi \
                      icon=󰖩 \
                      icon.font="${font}:Bold:14.0" \
                      icon.color="$NETWORK" \
                      update_freq=15 \
                      script="${wifiPlugin}"

    sketchybar --add item separator_network right \
                --set separator_network \
                      icon=│ \
                      icon.color="$COMMENT" \
                      icon.padding_left=4 \
                      icon.padding_right=4 \
                      background.drawing=off

    sketchybar --add item memory right \
                --set memory \
                      icon=󰍛 \
                      icon.font="${font}:Bold:14.0" \
                      icon.color="$SYSTEM" \
                      update_freq=15 \
                      script="${memoryPlugin}"

    sketchybar --add item cpu right \
                --set cpu \
                      icon=󰻠 \
                      icon.font="${font}:Bold:14.0" \
                      icon.color="$SYSTEM" \
                      update_freq=3 \
                      script="${cpuPlugin}"

    sketchybar --add bracket spaces_bracket '/space\..*/' \
                --set spaces_bracket \
                      background.color="$WORKSPACES_FILL" \
                      background.corner_radius=10 \
                      background.height=32

    sketchybar --add bracket system_bracket cpu memory \
                --set system_bracket \
                      background.color="$SYSTEM_FILL" \
                      background.corner_radius=10 \
                      background.height=32

    sketchybar --add bracket network_bracket wifi volume \
                --set network_bracket \
                      background.color="$NETWORK_FILL" \
                      background.corner_radius=10 \
                      background.height=32

    sketchybar --add bracket power_bracket power_icon battery sleep_prevent tailscale_serve \
                --set power_bracket \
                      background.color="$POWER_FILL" \
                      background.corner_radius=10 \
                      background.height=32

    sketchybar --add bracket datetime_bracket date time \
                --set datetime_bracket \
                      background.color="$CLOCK_FILL" \
                      background.corner_radius=10 \
                      background.height=32

    AEROSPACE="/run/current-system/sw/bin/aerospace"
    FOCUSED=$("$AEROSPACE" list-workspaces --focused 2>/dev/null || echo "1")
    sketchybar --trigger aerospace_workspace_change FOCUSED_WORKSPACE="$FOCUSED"

    sketchybar --update
  '';
in
{
  programs.sketchybar.enable = true;
  programs.sketchybar.config.text = sketchybarConfig;
}
