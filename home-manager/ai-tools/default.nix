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
    ./pi
  ];

  home.packages = [
    llmAgentsPkgs.ccusage
    cclensPkg
  ];
}
