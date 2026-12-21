{ config, username, ... }:
let
  loginShell = nshellShell;
  nshellShell = config.home-manager.users.${username}.programs.nshell.package;
  fishShell = config.programs.fish.package;
in
{
  users.knownUsers = [ username ];
  users.users.${username} = {
    uid = 501;
    gid = 20;
    home = "/Users/${username}";
    shell = loginShell;
    ignoreShellProgramCheck = true;
  };
  environment.shells = [
    nshellShell
    fishShell
  ];
  environment.systemPackages = [
    nshellShell
    fishShell
  ];

  # kern.maxfiles/kern.maxfilesperproc are independent of launchd's own default
  # process rlimit (256 soft), so raising only the sysctl ceiling does nothing
  # for launchd-spawned processes; sysctl must run before launchctl limit,
  # hence one ordered daemon.
  launchd.daemons.sysctl-max-files = {
    serviceConfig = {
      Label = "org.nixos.sysctl-max-files";
      ProgramArguments = [
        "/bin/sh"
        "-c"
        "/usr/sbin/sysctl -w kern.maxfiles=1048576 kern.maxfilesperproc=524288 && /bin/launchctl limit maxfiles 65536 524288"
      ];
      RunAtLoad = true;
    };
  };

  # 999 is xnu's hard ceiling (PTMX_MAX_HARD); the kernel ignores larger values
  # without an error, leaving the default of 511 in place.
  launchd.daemons.sysctl-ptmx-max = {
    serviceConfig = {
      Label = "org.nixos.sysctl-ptmx-max";
      ProgramArguments = [
        "/usr/sbin/sysctl"
        "-w"
        "kern.tty.ptmx_max=999"
      ];
      RunAtLoad = true;
    };
  };

  # Disabled: nix-darwin's manual-html build fails on current nixpkgs-unstable
  # (uses a removed nixos-render-docs flag). man/info pages are unaffected.
  documentation.doc.enable = false;

  # Also disabled: its internal rollback eval hits the same doc-build failure.
  system.tools.darwin-uninstaller.enable = false;

  # time.timeZone is left unset (the Mac is already on Asia/Tokyo): during activation nix-darwin's
  # `systemsetup -listtimezones | grep -q "^ Asia/Tokyo$"` check fails although the same command run
  # by hand prints that line, and `set -e` then aborts activation before home-manager runs.

  power.restartAfterFreeze = true;
  power.sleep.allowSleepByPowerButton = true;

  system.primaryUser = username;
  system.stateVersion = 5;

  system.startup.chime = false;

  system.keyboard.enableKeyMapping = true;
  system.keyboard.remapCapsLockToControl = true;

  system.defaults.SoftwareUpdate.AutomaticallyInstallMacOSUpdates = true;
  system.defaults.LaunchServices.LSQuarantine = false;

  system.defaults.NSGlobalDomain = {
    _HIHideMenuBar = true;
    AppleShowAllExtensions = true;
    AppleInterfaceStyle = "Dark";
    ApplePressAndHoldEnabled = false;
    InitialKeyRepeat = 15;
    KeyRepeat = 2;
    NSAutomaticCapitalizationEnabled = false;
    NSAutomaticDashSubstitutionEnabled = false;
    NSAutomaticPeriodSubstitutionEnabled = false;
    NSAutomaticQuoteSubstitutionEnabled = false;
    NSAutomaticSpellingCorrectionEnabled = false;
    NSNavPanelExpandedStateForSaveMode = true;
    NSNavPanelExpandedStateForSaveMode2 = true;
  };

  system.defaults.finder = {
    AppleShowAllFiles = true;
    AppleShowAllExtensions = true;
    _FXShowPosixPathInTitle = true;
    ShowPathbar = true;
    ShowStatusBar = true;
    FXEnableExtensionChangeWarning = false;
  };

  system.defaults.dock = {
    autohide = true;
    show-recents = false;
    launchanim = false;
  };

  system.defaults.trackpad = {
    Clicking = true;
    Dragging = true;
    TrackpadThreeFingerDrag = false;
    TrackpadThreeFingerHorizSwipeGesture = 2;
    TrackpadThreeFingerVertSwipeGesture = 2;
  };

  system.defaults.controlcenter.BatteryShowPercentage = true;

  system.defaults.WindowManager.EnableStandardClickToShowDesktop = false;
}
