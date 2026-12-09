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
    ./pi
  ];

  home.packages = [
    llmAgentsPkgs.ccusage
    cclensPkg
  ];
}
