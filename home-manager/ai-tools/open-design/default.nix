{
  config,
  lib,
  pkgs,
  nurPkgs,
  ...
}:
let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  inherit (import ../shared { inherit lib; }) openDesign;
  logFile = "${config.home.homeDirectory}/Library/Logs/open-design.log";
in
# Open Design is wanted on M4-Max only, the one Darwin host.
lib.mkIf isDarwin {
  home.packages = [ nurPkgs.open-design ];

  # The daemon serves the web UI and its API together at http://127.0.0.1:7456/; shared.mcpServers
  # points `od mcp` at the same address.
  launchd.agents.open-design = {
    enable = true;
    config = {
      ProgramArguments = [
        (lib.getExe nurPkgs.open-design)
        "--no-open"
      ];
      EnvironmentVariables = {
        OD_DATA_DIR = "${config.home.homeDirectory}/.od";
        OD_BIND_HOST = openDesign.host;
        OD_PORT = toString openDesign.port;
        # Open Design runs the agent CLIs (claude, codex) it finds on PATH.
        PATH = lib.concatStringsSep ":" [
          "${config.home.profileDirectory}/bin"
          "/run/current-system/sw/bin"
          "/nix/var/nix/profiles/default/bin"
          "/usr/bin"
          "/bin"
          "/usr/sbin"
          "/sbin"
        ];
      };
      RunAtLoad = true;
      KeepAlive = true;
      ThrottleInterval = 10;
      StandardOutPath = logFile;
      StandardErrorPath = logFile;
    };
  };
}
