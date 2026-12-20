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
  dataDir = "${config.home.homeDirectory}/.od";

  # The upstream binary is named `od`, which on PATH would shadow /usr/bin/od (octal dump) for every
  # shell and agent. The launchd agent and `od mcp` use the absolute path; the agents the daemon spawns
  # get its CLI as $OD_BIN.
  openDesignCli = pkgs.writeShellScriptBin "open-design" ''
    exec ${lib.getExe nurPkgs.open-design} "$@"
  '';

  # Keys of ~/.od/app-config.json pinned on every activation. The daemon rewrites the file from the web
  # UI and rereads it per request, so the declared keys are merged in and the rest stay the UI's.
  appConfig = {
    # The web UI routes to the first-run onboarding until onboardingCompleted is true, and shows the
    # privacy consent banner while privacyDecisionAt is null. Telemetry is decided below, so both are
    # marked done; privacyDecisionAt only has to be a non-negative number.
    onboardingCompleted = true;
    privacyDecisionAt = 0;
    agentId = "claude";
    agentModels.claude.model = "opus";
    designSystemId = "default";
    # Injected into every run's system prompt. The daemon applies designSystemId only to runs with no
    # project, so this is the app-wide rule that a project's design system or imported repository is binding.
    customInstructions = lib.concatStringsSep " " [
      "Treat the project's design system and the existing tokens, components, and screens in an imported repository as the product's existing design system."
      "Use only their colors, fonts, type scale, and component classes."
      "Do not introduce a palette, typeface, gradient, or component style that they do not define."
      "If a needed value is missing, say so in the final message instead of inventing one."
    ];
    telemetry = {
      metrics = false;
      content = false;
    };
  };
  appConfigJson = pkgs.writeText "open-design-app-config.json" (builtins.toJSON appConfig);
  axe = pkgs.fetchurl {
    url = "https://unpkg.com/axe-core@4.14.1/axe.min.js";
    hash = "sha256-KTSJmUUM3yhJqOcLeRL8LahahJ2jnA0NU5T1HUqe2Vw=";
  };
  measurementPython = pkgs.python3.withPackages (p: [ p.playwright ]);
  formalPython = pkgs.python3.withPackages (p: [ p.z3-solver ]);
  openDesignMeasure = pkgs.writeShellScriptBin "open-design-measure" ''
    export OPEN_DESIGN_AXE=${axe}
    exec ${measurementPython}/bin/python ${./measure.py} "$@"
  '';
  openDesignFormal = pkgs.writeShellScriptBin "open-design-formal" ''
    export OPEN_DESIGN_REQUIRE_Z3=1
    exec ${formalPython}/bin/python -I ${./formal_ui.py} "$@"
  '';
  openDesignRegister = pkgs.writeShellScriptBin "open-design-register" ''
    exec ${pkgs.python3}/bin/python -I ${./design_system.py} "$@"
  '';
in
# Open Design is wanted on M4-Max only, the one Darwin host.
lib.mkIf isDarwin {
  home.packages = [
    openDesignCli
    openDesignMeasure
    openDesignFormal
    openDesignRegister
  ];

  programs.agent-skills.sources.open-design.path = ./skills;
  programs.agent-skills.sources.open-design.filter.maxDepth = 1;
  programs.agent-skills.skills.enableAll = [ "open-design" ];

  home.activation.openDesignAppConfig = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    app_config=${lib.escapeShellArg "${dataDir}/app-config.json"}
    if [ -z "''${DRY_RUN:-}" ]; then
      mkdir -p ${lib.escapeShellArg dataDir}
      tmp="$(mktemp "$app_config.XXXXXX")"
      if [ -e "$app_config" ]; then
        ${lib.getExe pkgs.jq} -s '.[0] * .[1]' "$app_config" ${appConfigJson} >"$tmp"
      else
        cat ${appConfigJson} >"$tmp"
      fi
      mv "$tmp" "$app_config"
    fi
  '';

  # The daemon serves the web UI and its API together at http://127.0.0.1:7456/; shared.mcpServers
  # points `od mcp` at the same address. The UI does not work at http://localhost:7456/: the daemon
  # treats the other loopback name as its preview origin and answers the UI's API calls with 403.
  launchd.agents.open-design = {
    enable = true;
    config = {
      ProgramArguments = [
        (lib.getExe nurPkgs.open-design)
        "--no-open"
      ];
      EnvironmentVariables = {
        OD_DATA_DIR = dataDir;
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
