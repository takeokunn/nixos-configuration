"""nshell behind nshell-mcp-proxy, as Claude Code and Codex start it. Runs in the Nix sandbox only:
it starts a real server with --approve confirm.

Environment: PROXY_CLAUDE, PROXY_CODEX (the wrapper executables), PROXY_SCRIPT, NSHELL_BIN.
"""

import json
import os
import subprocess
import sys
import tempfile

ARGS = ["--mcp", "--approve", "confirm"]
failures = []


def check(label, condition):
    if not condition:
        failures.append(label)


class Server:
    def __init__(self, command, workdir, env):
        self.process = subprocess.Popen(
            command, cwd=workdir, env=env, stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True
        )
        self.last = 0
        self.request(
            "initialize",
            {"protocolVersion": "2025-06-18", "capabilities": {}, "clientInfo": {"name": "test", "version": "0"}},
        )
        self.send({"jsonrpc": "2.0", "method": "notifications/initialized"})

    def send(self, message):
        self.process.stdin.write(json.dumps(message) + "\n")
        self.process.stdin.flush()

    def request(self, method, params):
        self.last += 1
        self.send({"jsonrpc": "2.0", "id": self.last, "method": method, "params": params})
        while True:
            line = self.process.stdout.readline()
            if not line:
                raise RuntimeError(f"server closed while waiting for {method}")
            message = json.loads(line)
            if message.get("id") == self.last and "method" not in message:
                return message

    def run(self, command, **arguments):
        arguments = {"input": command, "lang": "sh", **arguments}
        result = self.request("tools/call", {"name": "run", "arguments": arguments})["result"]
        return "".join(item.get("text", "") for item in result["content"]), bool(result.get("isError"))

    def close(self):
        self.process.stdin.close()
        check("server exit status", self.process.wait(timeout=30) == 0)


home = tempfile.mkdtemp()
workdir = os.path.realpath(tempfile.mkdtemp())
base = dict(os.environ, HOME=home, GH_TOKEN="fixture-value", GH_HOST="github.example", NIX_CONFIG="fixture-value")
base.pop("CLAUDECODE", None)
base.pop("CODEX_THREAD_ID", None)
# Assembled at run time so no scanner takes this file for a leak.
token = "ghp_" + "Z" * 36
secret_command = "printf 'ghp_'; printf 'Z%.0s' $(seq 36); printf '\\npassword=%s\\n' fixture-pw-value"

for agent, marker in (("claude", "CLAUDECODE"), ("codex", "CODEX_THREAD_ID")):
    server = Server([os.environ[f"PROXY_{agent.upper()}"], *ARGS], workdir, base)
    tools = server.request("tools/list", {})["result"]["tools"]
    check(f"{agent}: tools", sorted(t["name"] for t in tools) == ["explain", "run"])
    run_tool = next(t for t in tools if t["name"] == "run")
    check(f"{agent}: lang is sh", run_tool["inputSchema"]["properties"]["lang"]["enum"] == ["sh"])
    check(f"{agent}: lang is required", "lang" in run_tool["inputSchema"]["required"])

    text, failed = server.run("echo ran")
    check(f"{agent}: runs without approval: {text}", not failed and "ran" in text)

    server.run("mkdir -p sub && cd sub && export KEPT=yes")
    text, failed = server.run('pwd; echo "kept=${KEPT:-no}"')
    check(f"{agent}: cd does not carry over: {text}", workdir + "\n" in text + "\n" and f"{workdir}/sub" not in text)
    check(f"{agent}: export does not carry over: {text}", "kept=no" in text)
    check(f"{agent}: no directory line or warning: {text}", "\ncwd: " not in text and "warning" not in text)
    # Each run has a server of its own, so nothing a script leaves in its server reaches the next.
    first, _ = server.run('echo "server=$PPID"')
    second, _ = server.run('echo "server=$PPID"')
    check(f"{agent}: a new server per run: {first} {second}", "server=" in first and first != second)
    state = os.path.join(home, ".local", "state", "nshell-mcp-proxy")
    records = [n for n in os.listdir(state) if n.startswith(f"{os.getpid()}.")]
    check(f"{agent}: directory recorded for the adapter: {records}", len(records) == 1)
    if records:
        with open(os.path.join(state, records[0]), encoding="utf-8") as handle:
            check(f"{agent}: recorded directory", handle.read() == workdir)

    text, failed = server.run(f'echo "marker=${{{marker}:-none}}"')
    check(f"{agent}: agent marker for gh-secret-guard: {text}", "marker=none" not in text and "marker=" in text)
    text, failed = server.run('echo "t=${GH_TOKEN:-none} c=${NIX_CONFIG:-none} h=${GH_HOST:-none}"')
    check(f"{agent}: scrubbed variables: {text}", "t=none c=none h=github.example" in text)

    for label, command, status in (("success", secret_command, False), ("failure", secret_command + "; exit 3", True)):
        text, failed = server.run(command)
        check(f"{agent}: {label} status", failed == status)
        check(f"{agent}: {label} token redacted", token not in text and "[REDACTED:github-token]" in text)
        check(f"{agent}: {label} password redacted", "fixture-pw-value" not in text)
    text, failed = server.run(secret_command + " >&2; exit 1")
    check(f"{agent}: stderr redacted", token not in text and "fixture-pw-value" not in text)

    # nshell's own block rule holds with --approve confirm.
    text, failed = server.run("rm -rf /")
    check(f"{agent}: rm on the root is blocked by nshell: {text}", failed and "BLOCK" in text.upper())

    for label, arguments in (("lang nshell", {"lang": "nshell"}), ("no lang", {"lang": None})):
        params = {"name": "run", "arguments": {"input": "echo reached", **arguments}}
        if arguments["lang"] is None:
            del params["arguments"]["lang"]
        result = server.request("tools/call", params)["result"]
        check(f"{agent}: {label} refused", result["isError"] and "reached" not in result["content"][0]["text"])
    check(f"{agent}: other methods", "error" in server.request("complete", {}))
    reply = server.request("tools/call", {"name": "state", "arguments": {}})
    check(f"{agent}: other tools", "error" in reply)
    server.close()
    check(f"{agent}: directory record removed", not os.listdir(state))

MATCHER = "^mcp__(plugin_hm_)?nshell__run$"


def run_once(agent, redactor, policy, env):
    """Send one run to the proxy started from the script and return everything it wrote."""
    call = {"name": "run", "arguments": {"input": "printf 'hidden-%s' output", "lang": "sh"}}
    command = [sys.executable, "-I", os.environ["PROXY_SCRIPT"], "--agent", agent, "--redactor", redactor]
    command += ["--policy", policy, "--matcher", MATCHER, "--", os.environ["NSHELL_BIN"], *ARGS]
    done = subprocess.run(
        command,
        cwd=workdir,
        env=env,
        input=json.dumps({"jsonrpc": "2.0", "id": 1, "method": "tools/call", "params": call}) + "\n",
        capture_output=True,
        text=True,
        timeout=60,
    )
    return done.stdout


def policy_file(text):
    with tempfile.NamedTemporaryFile("w", dir=home, delete=False) as handle:
        handle.write(text)
        return handle.name


hooked = policy_file(json.dumps({"matcher": MATCHER}))
base.pop("CLAUDE_CODE_SIMPLE", None)
minimal = dict(base, CLAUDE_CODE_SIMPLE="1")

out = run_once("claude", "false", hooked, base)
check("a failed redaction withholds the output", "withheld" in out and "hidden-output" not in out)
out = run_once("claude", "cat", hooked, base)
check(f"a run with the hooks in force: {out}", "hidden-output" in out)
out = run_once("codex", "cat", hooked, minimal)
check(f"codex does not read the claude minimal mode: {out}", "hidden-output" in out)
for label, agent, policy, env in (
    ("no policy file", "claude", os.path.join(home, "absent"), base),
    ("no policy file", "codex", os.path.join(home, "absent"), base),
    ("a policy without the hooks", "claude", policy_file("{}"), base),
    ("claude --bare", "claude", hooked, minimal),
):
    out = run_once(agent, "cat", policy, env)
    check(f"{agent}, {label}: nshell keeps asking: {out}", "E_NEEDS_APPROVAL" in out and "hidden-output" not in out)

for failure in failures:
    print("FAIL", failure)
print(f"nshell proxy: failed: {len(failures)}")
sys.exit(1 if failures else 0)
