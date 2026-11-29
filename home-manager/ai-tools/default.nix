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
  ];

  home.packages = [
    llmAgentsPkgs.ccusage
    cclensPkg
  ];
}
