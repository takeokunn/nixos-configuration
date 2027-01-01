"""Stdio MCP proxy in front of `nshell --mcp` for Claude Code and Codex.

  nshell-mcp-proxy.py --agent claude|codex --redactor CMD --policy FILE --matcher TEXT
                      --scrub NAME... -- SERVER [ARG...]

It gives `run` what the Bash tool of those agents has and the server alone does not:
- every message from the server passes through CMD, which removes token-shaped strings, also from a
  failed run that no PostToolUse hook sees. A message CMD cannot process is withheld.
- each `run` goes to a server of its own, so no directory, export, or shell state reaches the next
  one, and a hook judging one command sees all that shapes it.
- the scrubbed variables are removed, and the marker gh-secret-guard reads for agents is set.
- only `lang: "sh"` runs, which is what the hooks can inspect.
- a run without a timeout gets the Bash tool's five minutes instead of the server's two.
- its directory is recorded for nshell-adapter.py, which blocks a run meant for another one.

The server keeps asking before a run, by losing its --approve argument, unless FILE, the managed
policy of the agent, holds TEXT, the matcher of the hooks on `run`, and the agent runs its hooks.
"""

import atexit
import json
import os
import subprocess
import sys
import threading

STATE = os.path.join(".local", "state", "nshell-mcp-proxy")
METHODS = frozenset(["initialize", "ping", "tools/list", "tools/call"])
TOOLS = frozenset(["run", "explain"])
DEFAULT_TIMEOUT = 300
NOTE = (
    ' Here lang must be "sh". Each run starts afresh in the directory this session was started in:'
    " cd and export do not carry over. If your working directory is another one, such as a worktree,"
    " start the input with `cd /absolute/path &&`. Do the same when a jj or push command is refused"
    " because the hook does not know the directory. A run is stopped after 300 seconds unless you pass"
    " timeout (seconds, up to 1200), as a long build or test needs."
)

output_lock = threading.Lock()


def send(message):
    with output_lock:
        sys.stdout.write(json.dumps(message) + "\n")
        sys.stdout.flush()


def refuse(request_id, text):
    send({"jsonrpc": "2.0", "id": request_id, "result": {"content": [{"type": "text", "text": text}], "isError": True}})


def error(request_id, code, text):
    send({"jsonrpc": "2.0", "id": request_id, "error": {"code": code, "message": text}})


def redact(redactor, message):
    try:
        done = subprocess.run([redactor], input=json.dumps(message).encode(), capture_output=True, timeout=60)
        if done.returncode == 0:
            return json.loads(done.stdout)
    except (OSError, ValueError, subprocess.SubprocessError):
        pass
    return None


def adjust_tools(message):
    tools = message.get("result", {}).get("tools")
    if not isinstance(tools, list):
        return
    message["result"]["tools"] = [t for t in tools if t.get("name") in TOOLS]
    for tool in message["result"]["tools"]:
        if tool.get("name") != "run":
            continue
        tool["description"] = tool.get("description", "") + NOTE
        schema = tool.get("inputSchema", {})
        lang = schema.get("properties", {}).get("lang")
        if lang is not None:
            lang.update({"enum": ["sh"], "default": "sh"})
            schema["required"] = sorted(set(schema.get("required", [])) | {"input", "lang"})


def drop_directory_line(message):
    """Remove nshell's `cwd:` line: the directory does not carry over to the next run."""
    for item in message.get("result", {}).get("content", []):
        if item.get("type") != "text":
            continue
        head, separator, body = item["text"].partition("\n--- ")
        head = "\n".join(line for line in head.split("\n") if not line.startswith("cwd: "))
        item["text"] = head + separator + body


def deliver(redactor, message, method):
    """Send a message of a server to the client, redacted."""
    request_id = message.get("id") if "method" not in message else None
    clean = redact(redactor, message)
    if clean is None:
        if request_id is not None:
            refuse(request_id, "Output withheld: the secret redaction failed.")
        return
    if method == "tools/list":
        adjust_tools(clean)
    elif method == "tools/call":
        drop_directory_line(clean)
    send(clean)


def start(command, environment):
    return subprocess.Popen(
        command, stdin=subprocess.PIPE, stdout=subprocess.PIPE, env=environment, text=True, encoding="utf-8", errors="replace"
    )


def write(server, message):
    server.stdin.write(json.dumps(message) + "\n")
    server.stdin.flush()


def run_alone(context, message, initialize):
    command, environment, redactor = context
    request_id = message["id"]
    try:
        server = start(command, environment)
        write(server, {"jsonrpc": "2.0", "id": "proxy-initialize", "method": "initialize", "params": initialize})
        write(server, {"jsonrpc": "2.0", "method": "notifications/initialized"})
        write(server, message)
        answered = False
        for line in server.stdout:
            try:
                reply = json.loads(line)
                reply_id = reply.get("id")
            except (ValueError, AttributeError):
                continue
            if "method" in reply:
                if reply_id is None:
                    deliver(redactor, reply, None)
                else:
                    write(server, {"jsonrpc": "2.0", "id": reply_id, "error": {"code": -32601, "message": "unsupported"}})
            elif reply_id == request_id:
                deliver(redactor, reply, "tools/call")
                answered = True
                break
        server.stdin.close()
        try:
            server.wait(timeout=10)
        except subprocess.TimeoutExpired:
            server.kill()
        if not answered:
            refuse(request_id, "nshell ended without a result.")
    except OSError:
        refuse(request_id, "nshell could not be run.")


def from_server(server, redactor, pending):
    for line in server.stdout:
        try:
            message = json.loads(line)
            request_id = message.get("id") if "method" not in message else None
        except (ValueError, AttributeError):
            continue
        method = pending.pop(json.dumps(request_id), None) if request_id is not None else None
        deliver(redactor, message, method)


def from_client(server, context, pending):
    initialize = {"protocolVersion": "2025-06-18", "capabilities": {}, "clientInfo": {"name": "nshell-mcp-proxy", "version": "1"}}
    runs = []
    for line in sys.stdin:
        if not line.strip():
            continue
        try:
            message = json.loads(line)
        except ValueError:
            error(None, -32700, "parse error")
            continue
        if not isinstance(message, dict):
            error(None, -32600, "batch requests are not supported")
            continue
        method = message.get("method")
        request_id = message.get("id")
        if method is not None:
            if not (isinstance(method, str) and (method in METHODS or method.startswith("notifications/"))):
                if request_id is not None:
                    error(request_id, -32601, "method not found")
                continue
            if method == "initialize" and isinstance(message.get("params"), dict):
                initialize = message["params"]
            if method == "tools/call":
                if request_id is None:
                    continue
                params = message.get("params")
                arguments = params.get("arguments") if isinstance(params, dict) else None
                name = params.get("name") if isinstance(params, dict) else None
                if name not in ("run", "explain") or not isinstance(arguments, dict):
                    error(request_id, -32602, "only run and explain are available")
                    continue
                if name == "run":
                    command = arguments.get("input")
                    if arguments.get("lang") != "sh" or not isinstance(command, str) or not command or "\0" in command:
                        refuse(request_id, 'nshell run needs a non-empty input and lang "sh".')
                        continue
                    arguments.setdefault("timeout", DEFAULT_TIMEOUT)
                    thread = threading.Thread(target=run_alone, args=(context, message, initialize), daemon=True)
                    thread.start()
                    runs.append(thread)
                    continue
            if request_id is not None:
                pending[json.dumps(request_id)] = method
        write(server, message)
    for thread in runs:
        thread.join()
    server.stdin.close()


def register_directory():
    """Record the directory nshell runs in, under the agent's pid, for as long as this runs."""
    state = os.path.join(os.path.expanduser("~"), STATE)
    path = os.path.join(state, f"{os.getppid()}.{os.getpid()}")
    try:
        os.makedirs(state, mode=0o700, exist_ok=True)
        for name in os.listdir(state):
            try:
                os.kill(int(name.rsplit(".", 1)[1]), 0)
            except ProcessLookupError:
                os.unlink(os.path.join(state, name))
            except (OSError, ValueError, IndexError):
                pass
        with open(path, "w", encoding="utf-8") as handle:
            handle.write(os.getcwd())
        atexit.register(os.unlink, path)
    except OSError:
        # The adapter then asks every command to name its directory.
        pass


def hooks_in_force(agent, policy, matcher, environment):
    # `claude --bare` skips the hooks of managed settings and still loads a server passed to it.
    if agent == "claude" and environment.get("CLAUDE_CODE_SIMPLE"):
        return False
    try:
        with open(policy, encoding="utf-8") as handle:
            return matcher in handle.read()
    except (OSError, UnicodeDecodeError):
        return False


def without_approval(command):
    kept, skip = [], False
    for argument in command:
        if skip or argument == "--approve" or argument.startswith("--approve="):
            skip = argument == "--approve"
            continue
        kept.append(argument)
    return kept


def main(argv):
    separator = argv.index("--")
    options, command = argv[:separator], argv[separator + 1 :]
    agent = options[options.index("--agent") + 1]
    redactor = options[options.index("--redactor") + 1]
    policy = options[options.index("--policy") + 1]
    matcher = options[options.index("--matcher") + 1]
    if not hooks_in_force(agent, policy, matcher, os.environ):
        command = without_approval(command)
        print("nshell-mcp-proxy: the protection hooks are not in force, so nshell keeps asking", file=sys.stderr)
    environment = dict(os.environ)
    for position, option in enumerate(options):
        if option == "--scrub":
            environment.pop(options[position + 1], None)
    marker = {"claude": ("CLAUDECODE", "1"), "codex": ("CODEX_THREAD_ID", "nshell-mcp")}[agent]
    environment.setdefault(*marker)
    sys.stdin.reconfigure(encoding="utf-8", errors="replace")
    register_directory()
    server = start(command, environment)
    pending = {}
    context = (command, environment, redactor)
    reader = threading.Thread(target=from_client, args=(server, context, pending), daemon=True)
    reader.start()
    from_server(server, redactor, pending)
    reader.join(timeout=10)
    return server.wait()


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
