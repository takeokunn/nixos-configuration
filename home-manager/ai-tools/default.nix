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
    ./gbrain
  ];

  home.packages = [
    llmAgentsPkgs.ccusage
    # DeepSeek Harness, launched as a coding-agent worker by the agent orchestrator.
    llmAgentsPkgs.dsh
    cclensPkg
  ];

  # Turn off dsh's OpenTelemetry session telemetry for dsh started from a shell; the orchestrator
  # sets the same variable on the dsh it launches.
  home.sessionVariables.DSH_TELEMETRY_DISABLED = "1";
}
