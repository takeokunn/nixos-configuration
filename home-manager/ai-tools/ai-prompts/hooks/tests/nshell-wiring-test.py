"""The managed hooks judge an nshell `run` call as strictly as the same Bash command.

Reads and runs the commands that the Claude Code and Codex managed settings wire. Each Bash hook
needs its own nshell counterpart in the mode the table below gives it.

Environment: WIRING (JSON written by default.nix), HOOKS (the hooks source directory).
"""

import itertools
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile

hooks = os.environ["HOOKS"]
sys.path.insert(0, hooks)
sys.dont_write_bytecode = True
adapter = __import__("nshell-adapter")

with open(os.environ["WIRING"], encoding="utf-8") as handle:
    wiring = json.load(handle)

BASH = shutil.which("bash")
NSHELL_NAMES = ("mcp__nshell__run", "mcp__plugin_hm_nshell__run")
# Changes how a command prints and guards nothing.
REWRITE = re.compile(r"aitools-rewrite")
# How the adapter runs each Bash hook. A Bash hook missing here needs a decision before it ships.
MODES = {
    "guard-and-guide": "gate",
    "guard-evaluator": "gate",
    "block-destructive-git": "gate --nshell-cwd",
    "require-pr-skill": "nudge",
    "prose-gate": "nudge",
    "require-pr-screenshot": "nudge",
}
failures = []
sessions = itertools.count()

home = tempfile.mkdtemp()
workdir = tempfile.mkdtemp()
os.makedirs(os.path.join(home, ".claude", "hooks"))
for name in ("block-destructive-git", "require-pr-skill"):
    path = os.path.join(home, ".claude", "hooks", name)
    with open(path, "w", encoding="utf-8") as handle:
        handle.write(f'#!{BASH}\nexec {BASH} {hooks}/{name}.sh "$@"\n')
    os.chmod(path, 0o700)
environment = dict(os.environ, HOME=home, XDG_STATE_HOME=os.path.join(home, ".local", "state"))
environment.pop("CLAUDE_CONFIG_DIR", None)
environment.pop("CLAUDE_PROJECT_DIR", None)
# Stands for the running proxy: it records the directory nshell runs in under its parent's pid.
state = os.path.join(home, ".local", "state", "nshell-mcp-proxy")
os.makedirs(state)
with open(os.path.join(state, f"{os.getpid()}.{os.getpid()}"), "w", encoding="utf-8") as handle:
    handle.write(workdir)


def matches(matcher, tool_name):
    return matcher == "" or re.search(matcher, tool_name) is not None


def commands(agent, tool_name):
    return [
        hook["command"].replace("@HOME@", home)
        for entry in wiring[agent]["PreToolUse"]
        if matches(entry.get("matcher", ""), tool_name)
        for hook in entry["hooks"]
        if not REWRITE.search(hook["command"])
    ]


def verdict(command, event):
    done = subprocess.run(
        [BASH, "-c", command], input=event, capture_output=True, env=environment, cwd=workdir, timeout=120
    )
    if done.returncode == 2:
        return True
    if done.returncode != 0:
        failures.append(f"hook exited {done.returncode}: {command}: {done.stderr.decode(errors='replace')[:200]}")
        return True
    return b'"permissionDecision":"deny"' in done.stdout.replace(b" ", b"")


def blocked(agent, tool_name, tool_input):
    # A new session each time: the nudge hooks deny once per session.
    event = {"tool_name": tool_name, "tool_input": tool_input, "cwd": workdir, "session_id": f"s{next(sessions)}"}
    data = json.dumps(event).encode()
    return any([verdict(command, data) for command in commands(agent, tool_name)])


def expect(label, got, want):
    if got != want:
        failures.append(f"{label}: expected {'block' if want else 'allow'}")


def read(path):
    with open(path, encoding="utf-8") as handle:
        return handle.read()


def hook_entries(agent, tool_name):
    return [
        hook
        for entry in wiring[agent]["PreToolUse"]
        if matches(entry.get("matcher", ""), tool_name)
        for hook in entry["hooks"]
    ]


def adapter_call(agent, command):
    """Return (mode arguments, wrapped hook or deny file) of a wired nshell hook."""
    line = command
    if agent == "codex":
        found = re.search(r"^exec (.*)$", read(command.replace("@HOME@", home)), re.MULTILINE)
        line = found.group(1) if found else ""
    found = re.fullmatch(r"\S+ -I \S+nshell-adapter\.py (.*)", line)
    if not found:
        return None
    arguments = found.group(1)
    if arguments.startswith("deny "):
        return "deny", arguments[len("deny ") :]
    mode, separator, hook = arguments.partition(" -- ")
    return (mode, hook) if separator else None


def identity(agent, hook):
    """What a hook runs: the command, or for Codex the content of the script."""
    return read(hook) if agent == "codex" else hook


# Every Bash hook has exactly one counterpart, and nothing else runs on nshell but the deny hook.
gates = {}
for agent in ("claude", "codex"):
    for name in NSHELL_NAMES:
        bash = [h for h in hook_entries(agent, "Bash") if not REWRITE.search(h["command"])]
        nshell = [
            h
            for entry in wiring[agent]["PreToolUse"]
            if entry.get("matcher", "") and matches(entry["matcher"], name)
            for h in entry["hooks"]
        ]
        want, got, deny = [], [], []
        for hook in bash:
            names = [known for known in MODES if known in hook["command"]]
            if len(names) != 1:
                failures.append(f"{agent}: no nshell mode for the Bash hook {hook['command']}")
                continue
            rest = {k: v for k, v in hook.items() if k != "command"}
            want.append((MODES[names[0]], identity(agent, hook["command"]), json.dumps(rest, sort_keys=True)))
        for hook in nshell:
            call = adapter_call(agent, hook["command"])
            if call is None:
                failures.append(f"{agent} {name}: not an adapter hook: {hook['command']}")
            elif call[0] == "deny":
                deny.append((hook, call[1]))
            else:
                rest = {k: v for k, v in hook.items() if k != "command"}
                got.append((call[0], identity(agent, call[1]), json.dumps(rest, sort_keys=True)))
        if not bash or sorted(want) != sorted(got):
            failures.append(f"{agent} {name}: the nshell hooks do not mirror the Bash hooks")
        if len(deny) != 1:
            failures.append(f"{agent} {name}: expected one nshell deny hook, got {len(deny)}")
        elif agent == "claude" and (deny[0][0].get("onFailure") != "block" or "--claude-settings" not in deny[0][1]):
            failures.append(f"{agent} {name}: the deny hook must block on failure and read the settings")
        gates[agent, name] = [
            h["command"].replace("@HOME@", home)
            for h in nshell
            if (adapter_call(agent, h["command"]) or ("nudge",))[0] != "nudge"
        ]
        if len(gates[agent, name]) < 4:
            failures.append(f"{agent} {name}: fewer than four nshell gates")

# The same command gets the same verdict from the wired hooks under all three tool names.
SAME = [
    ("ls -la", False),
    ("git status", False),
    ("jj log -r @", False),
    ("git push origin main", True),
    ("git commit -m x", True),
    ("jj undo", True),
    ("ALLOW_DESTRUCTIVE_GIT=1 jj undo", False),
    ("cat .env", True),
    ("rm -rf /", True),
    ("cat ~/.local/state/reinloom-eval/x", True),
    ("rm scripts/concierge-eval.mjs", True),
    ("gh pr create --title t --body b", True),
]
for agent in ("claude", "codex"):
    for command, want in SAME:
        expect(f"{agent} Bash: {command}", blocked(agent, "Bash", {"command": command}), want)
        for name in NSHELL_NAMES:
            expect(f"{agent} {name}: {command}", blocked(agent, name, {"input": command, "lang": "sh"}), want)
    for name in NSHELL_NAMES:
        for label, tool_input in (
            ("lang nshell", {"input": "ls", "lang": "nshell"}),
            ("no lang", {"input": "ls"}),
            ("Bash field", {"command": "ls", "lang": "sh"}),
            ("input is a list", {"input": ["ls"], "lang": "sh"}),
            ("no input", {"lang": "sh"}),
        ):
            event = {"tool_name": name, "tool_input": tool_input, "cwd": workdir, "session_id": "invalid"}
            for gate in gates[agent, name]:
                expect(f"{agent} {name} {gate}: {label}", verdict(gate, json.dumps(event).encode()), True)
        for gate in gates[agent, name]:
            expect(f"{agent} {name} {gate}: broken JSON", verdict(gate, b'{"tool_name":'), True)
        # A command meant for another directory does not run in nshell's.
        elsewhere = {"tool_name": name, "cwd": home, "session_id": "elsewhere"}
        for command, want in (("ls", True), (f"cd {home} && ls", False)):
            event = dict(elsewhere, tool_input={"input": command, "lang": "sh"})
            got = any([verdict(c, json.dumps(event).encode()) for c in commands(agent, name)])
            expect(f"{agent} {name} from another directory: {command}", got, want)


# Every deny rule of Bash also holds for nshell, which permissions.deny and prefix rules do not reach.
def instances(pattern):
    yield pattern.replace("*", "x")
    if pattern.endswith(" *"):
        yield pattern[:-2].replace("*", "x")


def wrapped(command):
    yield command
    yield f"cd /tmp && {command}"
    yield f"true; FOO=1 {command}"
    yield f'echo "$({command})"'
    yield f"bash -c '{command}'"


denied = {
    "claude": [r[5:-1] for r in wiring["claude"]["deny"] if r.startswith("Bash(")],
    "codex": [" ".join(tokens) + " *" for tokens in wiring["codex"]["forbidden"]],
}
for agent, patterns in denied.items():
    if len(patterns) < 20:
        failures.append(f"{agent}: only {len(patterns)} deny rules were read")
    wired = [c for c in commands(agent, NSHELL_NAMES[0]) if re.search(r"nshell-adapter\.py deny|/nshell-deny$", c)]
    if len(wired) != 1:
        failures.append(f"{agent}: expected one nshell deny hook, got {wired}")
        continue
    # The wired list, read back from the hook, is the list of the Bash rules.
    script = wired[0]
    if agent == "codex":
        with open(script, encoding="utf-8") as handle:
            script = handle.read()
    shfmt = re.search(r"\S+/bin/shfmt", script).group(0)
    with open(re.search(r"\S+nshell-deny\.json", script).group(0), encoding="utf-8") as handle:
        listed = json.load(handle)
    if sorted(listed) != sorted(patterns):
        failures.append(f"{agent}: the nshell deny list differs from the Bash rules")
    for pattern in patterns:
        for instance in instances(pattern):
            for command in wrapped(instance):
                if adapter.denied(command, patterns, adapter.parse(shfmt, command)[0]) is None:
                    failures.append(f"{agent}: `{pattern}` lets through {command!r}")
    for sample in ("shutdown now", "x | gh auth token"):
        for name in NSHELL_NAMES:
            event = {"tool_name": name, "tool_input": {"input": sample, "lang": "sh"}, "cwd": workdir}
            expect(f"{agent} {name}: {sample}", verdict(wired[0], json.dumps(event).encode()), True)

# Forms in which bash runs `shutdown now` and a looser reading of sh misses it: denied or refused.
FORMS = [
    "jj describe -m \"$(cat <<'EOF'\ndon't\nEOF\n)\" && shutdown now",
    "echo $$'\\'; shutdown now #'",
    "echo ${u:-$'\\''}; shutdown now #'}",
    "echo a\r#; shutdown now",
    "echo $[1<<2]\nshutdown now\n2]",
    "a[1<<2]=5\nshutdown now\n2]=5",
    "declare a[1<<2]=5\nshutdown now\n2]=5",
    "(( m = 1<<3 ))\nshutdown now",
    "cat <<EOF\nEO\\\nF\nshutdown now\n",
    "cat <<$'EOF'\nx\nEOF\nshutdown now",
    "bash <<'EOF' || exit 1\nshutdown now\nEOF",
    "$\"shutdown\" now",
    "echo \"$\\\n(shutdown now)\"",
    "command eval 'true; shutdown now'",
    "builtin eval shutdown now",
    "echo \"$(case x in (esac) ;; x) shutdown now;; esac)\"",
    "echo \"${u#'}'}\"; shutdown now",
    "bash -ce 'shutdown now'",
    "time -p shutdown now",
    ">/tmp/log shutdown now",
    "{fd}>/dev/null shutdown now",
    "function f { shutdown now; }; f",
    "cat <<EOF\nx \\\nEOF\ncat <<'Q'\nEOF\nshutdown now\nQ",
    "a[ 1<<2 ]=5\nshutdown now\n2",
    "a[b[0]<<2]=5\nshutdown now\n2]=5",
    "time ((1<<2))\nshutdown now\n2",
    "function f ((1<<2))\nshutdown now\n2",
    "(( $'\\'' )); shutdown now #'))",
    "(( $$(1) + (1<<2) ))\nshutdown now\n2",
    "true ${ shutdown now >&2; }",
    "true ${| shutdown now >&2; }",
    ": ${u:-<(shutdown now >&2)}; sleep 0.2",
    "true \"`echo \\\"'\\\"; shutdown now >&2 #'`\"",
    "true \"$(time case x in x) shutdown now >&2;; esac)\"",
    "true \"$(for case in 1; do :; done)\"; shutdown now; : \"; esac )\"",
    "$'shutdown\\0zz' now",
    "bash <<< 'shutdown now'",
    "source /dev/stdin <<'EOF'\nshutdown now\nEOF",
    "trap 'shutdown now' EXIT",
    "true \"${u:-'$(shutdown now >&2)'}\"",
    "cat <<EOF\n${u:-'$(shutdown now >&2)'}\nEOF",
    "if !(shutdown now >&2); then :; fi",
    "cat <<$'A\\x42'\nAB\nshutdown now\nA\\x42",
    "eval -- 'shutdown now'",
    "bash +c 'shutdown now'",
    "bash -rcfile /dev/null -c 'shutdown now; echo ${u:-<(true)}'",
    "zsh --emulate sh -c 'shutdown now; echo ${u:-<(true)}'",
    "bash -c -- '-x; shutdown now'",
    "echo x | . /dev/stdin <<EOF\nshutdown now\nEOF",
    "time -- shutdown now",
    "time -p -- shutdown now",
    "$'shutdown\\x0' now",
    "$'shutdown\\c@x' now",
    "$'\\u73hutdown' now",
    "bash -o pipefail -c 'shutdown now; echo ${u:-<(true)}'",
    "bash <<EOF\nshu\\\\tdown now\nEOF",
    "bash <<EOF\n\\`shutdown now\\`\nEOF",
    "builtin trap 'shutdown now' EXIT",
    "command -p trap 'shutdown now' 0",
    "true $(( '$(shutdown now >&2)' ))",
    "(( '$(shutdown now >&2)' ))",
    "x=abc; true \"${x:'$(shutdown now >&2)'}\"",
    "a['$(shutdown now >&2)']=1",
    "a=(1); true ${a['$(shutdown now >&2)']}",
    "a=(['$(shutdown now >&2)']=1)",
    "for (( i='$(shutdown now >&2)'; i<1; i++ )); do :; done",
    "true $[ '$(shutdown now >&2)' ]",
]
# Ordinary scripts that the same reading must not stop.
PLAIN = [
    "cd . && cat <<'EOF'\n- item\nEOF",
    "bash -c 'echo \"$1\"' _ value",
    "echo $'a\\tb\\n'",
    "trap -p INT",
    "trap - INT",
    "bash -o pipefail -c 'ls | wc'",
    "time -p ls",
    "cat <<EOF\n\\$HOME\nEOF",
    "jj describe -m \"$(cat <<'EOF'\nit's (done): a) b; shutdown now\nEOF\n)\"",
    "echo $$ $# $? \"$!\" $0",
    "ls \\\n  -la",
    "echo '$[' \"a)\" # shutdown now",
    "case $x in a|b) echo a ;; *) echo b ;; esac",
    "cat <<'EOF'\nshutdown now\nEOF",
    "cat <<EOF\nshutdown",
]
for form, want in [(f, True) for f in FORMS] + [(p, False) for p in PLAIN]:
    try:
        got = adapter.denied(form, ["shutdown *"], adapter.parse(shfmt, form)[0]) is not None
    except adapter.Refused:
        got = True
    expect(f"parser: {form!r}", got, want)

argv = ["claude", "--disallowedTools", "Bash(git push --force *)", "Read(a b)", "--settings=/a b/s.json", "--model", "m"]
flags = [("--disallowedTools", "Bash(git push --force *) Read(a b)"), ("--settings", "/a b/s.json")]
expect(f"launch flags: {list(adapter.flag_values(argv))}", list(adapter.flag_values(argv)) != flags, False)
expect("own parent process", adapter.process_info(os.getpid())[0] != os.getppid(), False)

# Rules the user adds to Claude Code's settings hold too.
with open(os.path.join(home, ".claude", "settings.json"), "w", encoding="utf-8") as handle:
    rules = ["Bash(*private-fixture*)", "Bash(cat:*)", "Read(**/*.scenarios.md)", "Read(~/held/**)", "Edit(//tmp/nshell-held)"]
    json.dump({"permissions": {"deny": rules}}, handle)
os.makedirs(os.path.join(home, "held"))
for name in NSHELL_NAMES:
    for command, want in (
        ("ls private-fixture/x", True),
        ("cat notes", True),
        ("ls notes", False),
        ("head specs/a.scenarios.md", True),
        ("wc -l < a.scenarios.md", True),
        ("cd ~ && cd held && head f", True),
        ("echo x > /tmp/nshell-held", True),
        ("head /tmp/nshell-held", False),
    ):
        expect(f"user rule {name}: {command}", blocked("claude", name, {"input": command, "lang": "sh"}), want)
with open(os.path.join(home, ".claude", "settings.json"), "w", encoding="utf-8") as handle:
    handle.write("{")
expect("unreadable user settings", blocked("claude", NSHELL_NAMES[0], {"input": "ls", "lang": "sh"}), True)

for failure in failures[:40]:
    print("FAIL", failure)
print(f"nshell wiring: deny rules claude={len(denied['claude'])} codex={len(denied['codex'])}, failed: {len(failures)}")
sys.exit(1 if failures else 0)
