import json
import re
import sys
from pathlib import Path

claude_path = Path(sys.argv[1])
owners = set(json.loads(sys.argv[2]))
claude = claude_path.read_text()
if not claude.strip():
    sys.exit(f"empty input: {claude_path}")

# The policy names owners as an explicit parenthesized list; the guards trust shared.trustedGithubOwners.
owner_match = re.search(r"GitHub owners?\s*\(([^)]*)\)", claude, re.I | re.S)
policy_owners = set(re.findall(r"`([a-zA-Z0-9-]+)`", owner_match.group(1))) if owner_match else set()
print(f"owners: policy={sorted(policy_owners)} trusted={sorted(owners)}")
if policy_owners != owners or "miseura" not in owners:
    sys.exit(f"CLAUDE owner list mismatch: policy={sorted(policy_owners)} trusted={sorted(owners)}")
