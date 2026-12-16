{
  config,
  lib,
  llmAgentsPkgs,
  cclensPkg,
  ...
}:
let
  shared = import ./shared { inherit lib; };
in
{
  imports = [
    ./antigravity
    ./claude-code
    ./codex
    ./cpuslot
    ./agent-skills
    ./dsh
    ./gbrain
    ./open-design
    ./qa-tools
    ./pi
  ];

  home.packages = [
    llmAgentsPkgs.ccusage
    cclensPkg
  ];

  # Playwright MCP fails every tool call while its --storage-state file is missing. -s also repairs
  # an empty file left by an interrupted write.
  home.activation.playwrightMcpStorageState = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    state=${lib.escapeShellArg "${config.home.homeDirectory}/${shared.playwrightStorageState}"}
    if [ ! -s "$state" ]; then
      run mkdir -p -m 700 "$(dirname "$state")"
      run sh -c 'umask 077 && printf "%s" "{\"cookies\":[],\"origins\":[]}" > "$1"' sh "$state"
    fi
  '';

  # The plan folder template /define copies to <git-common-dir>/.reinloom/plan/<slug>/ for a long run.
  xdg.dataFile."reinloom-long-run/template" = {
    source = ./ai-prompts/long-run/template;
    recursive = true;
  };
}
