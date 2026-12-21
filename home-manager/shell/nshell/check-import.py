import os
from pathlib import Path
import re
import subprocess
import sys

data_home = Path(os.environ.get("XDG_DATA_HOME") or Path.home() / ".local" / "share")
history = data_home / "nshell" / "history"
fish = subprocess.run(
    ["fish", "-c", 'history --show-time="%s "'],
    check=True,
    capture_output=True,
    text=True,
    timeout=30,
).stdout
fish_entries = set()
for line in fish.splitlines():
    timestamp, separator, command = line.partition(" ")
    if separator and timestamp.isdecimal() and command:
        fish_entries.add((command, int(timestamp) + 2208988800))

record = re.compile(r'\(:TEXT "((?:\\.|[^"\\])*)"\s+:TIMESTAMP (\d+)\b')
for match in record.finditer(history.read_text(encoding="utf-8")):
    command = re.sub(r"\\(.)", r"\1", match.group(1), flags=re.DOTALL)
    if (command, int(match.group(2))) in fish_entries:
        sys.exit(0)
sys.exit(1)
