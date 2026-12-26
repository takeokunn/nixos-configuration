{
  homebrew.enable = true;
  homebrew.onActivation.autoUpdate = true;
  homebrew.onActivation.upgrade = true;
  homebrew.onActivation.cleanup = "uninstall";
  homebrew.onActivation.extraFlags = [ "--force-cleanup" ];
  homebrew.brews = [
    "docker-credential-helper"
  ];
  homebrew.casks = [
    "aquaskk"
    "arto-app/tap/arto"
    "claude"
    "clickup"
    "docker-desktop"
    "font-sketchybar-app-font"
    "google-chrome"
    "microsoft-excel"
    "raycast"
    "sf-symbols"
    "slack"
    "slite"
    "zoom"
  ];
}
