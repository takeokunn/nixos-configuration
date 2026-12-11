{
  llmAgentsPkgs,
  cclensPkg,
  ...
}:
{
  imports = [
    ./claude-code
    ./codex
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

  # The plan folder template /define copies to <git-common-dir>/.reinloom/plan/<slug>/ for a long run.
  xdg.dataFile."reinloom-long-run/template" = {
    source = ./ai-prompts/long-run/template;
    recursive = true;
  };
}
