"""PreToolUse hooks for the `run` tool of the nshell MCP server.

The Bash hooks and permission rules of Claude Code and Codex do not fire for an MCP tool. This
presents a `run` call to them as a Bash call.

  nshell-adapter.py gate [--nshell-cwd] -- HOOK [ARG...]
  nshell-adapter.py nudge -- HOOK [ARG...]
      Run a Bash hook on the input. A gate blocks when it cannot judge; a nudge lets the call pass.
  nshell-adapter.py deny SHFMT PATTERNS_JSON [--claude-settings]
      Block commands that a Bash deny rule names, and commands meant for another directory than the
      one nshell runs in. SHFMT reads the script; what it cannot read is blocked. PATTERNS_JSON holds
      a list of Claude Code style globs. --claude-settings
      adds the Bash, Read, and Edit deny and ask rules of the settings files and launch flags.

Only `lang: "sh"` input can be judged: the hooks read sh syntax, not nshell's own language.
--nshell-cwd gives the hook the directory nshell runs in, which the proxy records, in place of the
event cwd. Without a record it gives a path that does not exist, so a command that depends on the
directory has to start with `cd <path> &&`.
"""

import ctypes
import glob
import json
import os
import re
import subprocess
import sys

TOOL = re.compile(r"mcp__(plugin_hm_)?nshell__run")
UNKNOWN_CWD = "/nonexistent/nshell-cwd-unknown"
PROXY_STATE = os.path.join(".local", "state", "nshell-mcp-proxy")
MAX_DEPTH = 12
MAX_MATCHES = 2000
ASSIGNMENT = re.compile(r"[A-Za-z_][A-Za-z0-9_]*(\[[^]]*\])?\+?=")
RESERVED = frozenset("! { } if then else elif fi while until do done".split())
WRAPPERS = frozenset(
    "builtin caffeinate command coproc doas env exec function nice nohup setsid stdbuf sudo time timeout xargs".split()
)
SHELLS = frozenset("bash dash sh zsh".split())
# Commands that only read the files they name, so an Edit rule does not concern their arguments.
READERS = frozenset(
    "cat cd cmp diff du echo file find grep head less ls more pwd readlink realpath rg stat tail test wc which [".split()
)
# Refused before parsing: control characters, and a line continuation that can split a token, which
# shfmt and bash need not read alike.
UNREADABLE = re.compile(r"[\x00-\x08\x0b-\x1f\x7f]|(?<![ \t])\\\n")
LEADING_CD = re.compile(
    r"""[ \t\n]*cd[ \t]+(?:'(/[^']*)'|"(/[^"$`\\]*)"|(/[^\s;&|$`*?\[\]<>(){}'"\\]*))[ \t]*&&"""
)


ANSI = re.compile(
    r"""\\(?:([abeEfnrtv\\'"?])|x([0-9a-fA-F]{1,2})|([0-7]{1,3})|u([0-9a-fA-F]{1,4})|U([0-9a-fA-F]{1,8})|(.))""",
    re.DOTALL,
)
ANSI_NAMED = dict(zip("abeEfnrtv", "\a\b\x1b\x1b\f\n\r\t\v"))


class Refused(Exception):
    pass


def read_event():
    """Return (event, command) for an nshell run call, and None for another tool."""
    try:
        event = json.loads(sys.stdin.buffer.read().decode("utf-8"))
    except (UnicodeDecodeError, ValueError, RecursionError):
        raise Refused("the hook event is not one JSON object")
    if not isinstance(event, dict) or not isinstance(event.get("tool_name"), str) or not event["tool_name"]:
        raise Refused("the hook event is not one JSON object with a tool_name")
    if not TOOL.fullmatch(event["tool_name"]):
        return None
    arguments = event.get("tool_input")
    if not isinstance(arguments, dict):
        raise Refused("tool_input is not an object")
    if arguments.get("lang") != "sh":
        raise Refused('send nshell run with lang "sh"; the protection hooks cannot inspect any other language')
    command = arguments.get("input")
    if not isinstance(command, str) or not command or "\0" in command:
        raise Refused("input must be a non-empty string without NUL")
    return event, command


def syntax_tree(shfmt, script):
    done = subprocess.run([shfmt, "-ln", "bash", "--to-json"], input=script, capture_output=True, timeout=30)
    if done.returncode != 0:
        reason = done.stderr.decode(errors="replace").strip().split("\n")[0][:160]
        raise Refused(f"shfmt cannot read the input as bash ({reason})")
    return json.loads(done.stdout)


def source_text(script, node):
    return script[node["Pos"]["Offset"] : node["End"]["Offset"]].decode(errors="replace")


def ansi_escape(match):
    named, short_hex, octal, unicode4, unicode8, other = match.groups()
    if named:
        return ANSI_NAMED.get(named, named)
    code = None
    if other is None:
        code = int(octal, 8) & 0xFF if octal else int(short_hex or unicode4 or unicode8, 16)
    if code is None or code > 0x10FFFF or 0xD800 <= code <= 0xDFFF:
        raise Refused("$'...' holds an escape that cannot be inspected")
    return chr(code)


def part_text(script, part, quoted=False):
    """Return what a part of a word stands for; an expansion stays as written."""
    kind = part.get("Type")
    if kind == "Lit":
        value = part.get("Value", "").replace("\\\n", "")
        return re.sub(r'\\([$`"\\])' if quoted else r"\\(.)", r"\1", value, flags=re.DOTALL)
    if kind == "SglQuoted":
        value = part.get("Value", "")
        if part.get("Dollar"):
            value = ANSI.sub(ansi_escape, value).split("\0")[0]  # bash cuts the string at a NUL
        return value
    if kind == "DblQuoted":
        return "".join(part_text(script, p, True) for p in part.get("Parts", []))
    return source_text(script, part)


def word_text(script, word):
    return "".join(part_text(script, part) for part in word.get("Parts", []))


def nodes(tree, own_shell=True):
    """Yield (node, whether it runs in the script's own shell) for every object of a syntax tree."""
    if isinstance(tree, list):
        for item in tree:
            yield from nodes(item, own_shell)
    elif isinstance(tree, dict):
        yield tree, own_shell
        inner = own_shell and tree.get("Type") not in ("Subshell", "CmdSubst", "ProcSubst")
        for value in tree.values():
            yield from nodes(value, inner)


def check_alike(node):
    """Refuse the forms shfmt reads as text that bash runs, or that end elsewhere in bash."""
    kind = node.get("Type")
    # `!( )` is a negated subshell unless extglob is on.
    if kind == "ExtGlob":
        raise Refused("write a subshell as `! ( )`; an extended glob cannot be inspected")
    if kind == "ParamExp":
        texts = (str(n.get("Value", "")) for n, _ in nodes(node) if n.get("Type") == "Lit")
        if any(re.search(r"[<>]\(|'", text) for text in texts):
            raise Refused("a quote or a process substitution inside ${ } cannot be inspected")
    # In arithmetic, a subscript or a quoted ${ }, bash runs a $( ) that single quotes surround.
    arithmetic = kind in ("ParamExp", "ArithmExp", "ArithmCmd", "CStyleLoop", "LetClause")
    evaluated = node if arithmetic else node.get("Index")
    if evaluated and any(
        n.get("Type") == "SglQuoted" and re.search(r"\$\(|`", str(n.get("Value", "")))
        for n, _ in nodes(evaluated)
    ):
        raise Refused("a quoted command substitution in arithmetic, a subscript or ${ } cannot be inspected")
    for redirect in node.get("Redirs", []):
        if redirect.get("Hdoc") and any(n.get("Dollar") for n, _ in nodes(redirect["Word"])):
            raise Refused("a heredoc delimiter written with $ cannot be inspected")


def statement(script, node):
    """Return (words with quotes removed, [(redirect, target)]) of one statement."""
    command = node.get("Cmd") or {}
    words = []
    if command.get("Type") == "CallExpr":
        words = [source_text(script, a) for a in command.get("Assigns", [])]
        words += [word_text(script, a) for a in command.get("Args", [])]
    elif command.get("Type") == "DeclClause":
        words = [command["Variant"]["Value"]] + [source_text(script, a) for a in command.get("Args", [])]
    redirects = [
        ((r.get("N") or {}).get("Value", "") + r["Op"], word_text(script, r["Word"]))
        for r in node.get("Redirs", [])
        if not r.get("Hdoc")
    ]
    return words, redirects


def command_word(words):
    """Return the position of the command after reserved words, wrappers, options and assignments."""
    for position, word in enumerate(words):
        if not (word in RESERVED or word in WRAPPERS or word.startswith("-") or ASSIGNMENT.match(word)):
            return position
    return len(words)


def inner_scripts(words):
    """Yield the strings a command runs: those of eval, trap, and a shell's -c."""
    position = command_word(words)
    if words[position : position + 1] in (["eval"], ["trap"]):
        operands = words[position + 1 :]
        operands = operands[1:] if operands[:1] == ["--"] else operands
        if words[position] == "eval":
            yield " ".join(operands)
        elif len(operands) > 1 and not operands[0].startswith("-"):
            yield operands[0]
    for position, argument in enumerate(words):
        if os.path.basename(argument) not in SHELLS:
            continue
        arguments = words[position + 1 :]
        if any(re.fullmatch(r"[-+][A-Za-z]*c[A-Za-z]*", a) for a in arguments):
            # Any operand can be the command string; following each shell's option grammar misses some.
            yield from (a for a in arguments if not a.startswith(("-", "+")) or re.search(r"[\s;&|<>()`$]", a))
            break


def heredoc_text(script, redirect):
    """Return what a heredoc feeds to its command."""
    text = source_text(script, redirect["Hdoc"])
    quoted = any(
        n.get("Type") in ("SglQuoted", "DblQuoted") or "\\" in str(n.get("Value", ""))
        for n, _ in nodes(redirect["Word"])
    )
    if quoted:
        return text
    return re.sub(r"\\([$`\\\n])", lambda match: "" if match[1] == "\n" else match[1], text)


def parse(shfmt, command, depth=0):
    """Return (every simple command, whether a `&` can put a leading cd in the background). Commands
    inside substitutions, eval and shell -c strings, and input fed to a shell are included."""
    if depth > MAX_DEPTH:
        raise Refused("commands are nested too deeply to inspect")
    if UNREADABLE.search(command):
        raise Refused("remove control characters and line continuations that have no space before them")
    script = command.encode()
    tree = syntax_tree(shfmt, script)
    commands, scripts = [], []
    background = False
    for node, own in nodes(tree):
        background = background or bool(own and (node.get("Background") or node.get("Coprocess")))
        check_alike(node)
    for top in tree.get("Stmts", []):
        found, fed = [], []
        for node, _ in nodes(top):
            if "Cmd" in node or "Redirs" in node:
                words, redirects = statement(script, node)
                # `time -- cmd` reads as a command named `--`.
                if stripped(words)[:1] and stripped(words)[0].startswith("-"):
                    raise Refused("a command that starts with - cannot be inspected (for time, drop the --)")
                if words or redirects:
                    found.append((words, redirects))
            for redirect in node.get("Redirs", []):
                if redirect.get("Hdoc"):
                    fed.append(heredoc_text(script, redirect))
                elif redirect.get("Op") == "<<<":
                    fed.append(word_text(script, redirect["Word"]))
        commands += found
        for words, _ in found:
            scripts += inner_scripts(words)
        if any(
            words[command_word(words) :][:1] in (["source"], ["."]) or any(os.path.basename(w) in SHELLS for w in words)
            for words, _ in found
        ):
            scripts += fed
    for text in scripts:
        commands += parse(shfmt, text, depth + 1)[0]
    return commands, background


def stripped(words):
    first = 0
    while first < len(words) and (ASSIGNMENT.match(words[first]) or words[first] in RESERVED):
        first += 1
    return words[first:]


def forms(words, redirects):
    """Yield the texts of a command that a Bash rule is matched against."""
    tail = [part for redirect in redirects for part in redirect]
    for extra in ([], tail) if tail else ([],):
        yield " ".join(words + extra)
        rest = stripped(words)
        if not rest:
            continue
        starts = range(len(rest)) if os.path.basename(rest[0]) in WRAPPERS else [0]
        for start in starts:
            yield " ".join(rest[start:] + extra)
            yield " ".join([os.path.basename(rest[start])] + rest[start + 1 :] + extra)


def glob_regex(pattern):
    if pattern.endswith(":*"):
        pattern = pattern[:-2] + " *"
    trailing = pattern.endswith(" *")
    if trailing:
        pattern = pattern[:-2]
    body = ".*".join(re.escape(part) for part in pattern.split("*"))
    return re.compile(body + ("( .*)?" if trailing else ""), re.DOTALL)


def denied(command, patterns, commands):
    """Return the first pattern that a simple command of the input matches."""
    # The whole input too: a rule such as `*name*` matches text that no single command holds.
    whole = command.strip()
    texts = []
    for words, redirects in commands:
        texts += forms(words, redirects)
    for pattern in patterns:
        regex = glob_regex(pattern)
        if any(regex.fullmatch(text) for text in ([whole] + texts if pattern.startswith("*") else texts)):
            return pattern
    return None


def path_glob(pattern):
    """Translate a gitignore style path pattern."""
    out, index = [], 0
    while index < len(pattern):
        if pattern.startswith("**/", index):
            out.append("(?:[^/]*/)*")
            index += 3
        elif pattern.startswith("**", index):
            out.append(".*")
            index += 2
        elif pattern[index] == "*":
            out.append("[^/]*")
            index += 1
        elif pattern[index] == "?":
            out.append("[^/]")
            index += 1
        elif pattern[index] == "[" and "]" in pattern[index + 2 :]:
            end = pattern.index("]", index + 2)
            body = pattern[index + 1 : end].replace("\\", "\\\\")
            out.append("[" + ("^" + body[1:] if body.startswith("!") else body) + "]")
            index = end + 1
        else:
            out.append(re.escape(pattern[index]))
            index += 1
    return "".join(out)


def path_rule(pattern, root):
    """Return the regexes over absolute paths of a Read or Edit rule of the settings at root."""
    if pattern.startswith("//"):
        anchored = [pattern[1:]]
    elif pattern.startswith("~/"):
        anchored = [os.path.expanduser("~") + pattern[1:]]
    elif pattern.startswith("/"):
        anchored = [root.rstrip("/") + pattern]
    else:
        name = pattern[2:] if pattern.startswith("./") else pattern
        return [re.compile(r"(?:.*/)?" + path_glob(name.rstrip("/")) + r"(?:/.*)?", re.IGNORECASE)]
    literal = re.split(r"[*?\[]", anchored[0])[0].rsplit("/", 1)[0]
    if literal and os.path.realpath(literal) != literal:
        anchored.append(os.path.realpath(literal) + anchored[0][len(literal) :])
    return [re.compile(path_glob(p.rstrip("/")) + r"(?:/.*)?", re.IGNORECASE) for p in anchored]


def named_paths(word, bases):
    """Yield the absolute paths a word of a command can name."""
    values = [word]
    if "=" in word:
        values.append(word.split("=", 1)[1])
    if word.startswith("-"):
        values += [word[i:] for i in [word.find("/"), word.find("~")] if i > 0]
    if word.startswith("@"):
        values.append(word[1:])
    for value in values:
        value = re.sub(r"^\$(HOME\b|\{HOME\})", "~", value)
        if not value:
            continue
        value = os.path.expanduser(value)
        for base in bases:
            path = os.path.normpath(os.path.join(base, value))
            found = [path]
            if re.search(r"[*?\[]", value):
                matches = glob.iglob(path)
                found += [match for _, match in zip(range(MAX_MATCHES + 1), matches)]
                if len(found) > MAX_MATCHES:
                    raise Refused("a glob matches too many files to check against the path rules")
            for item in found:
                yield item
                yield os.path.realpath(item)


def denied_path(commands, rules, cwd, directories=()):
    """Return the first Read or Edit rule that a path named by a command matches."""
    if not rules:
        return None
    bases = list(dict.fromkeys([cwd, *directories]))
    for words, _ in commands:
        rest = stripped(words)
        if len(rest) > 1 and rest[0] in ("cd", "pushd"):
            target = os.path.expanduser(rest[-1])
            bases = list(dict.fromkeys(bases + [os.path.normpath(os.path.join(base, target)) for base in bases]))
            if len(bases) > 64:
                raise Refused("too many directory changes to check against the path rules")
    for words, redirects in commands:
        rest = stripped(words)
        name = os.path.basename(rest[0]) if rest else ""
        arguments = rest[1:] + (rest[:1] if rest and "/" in rest[0] else [])
        reads = arguments + [target for operator, target in redirects if "<" in operator]
        writes = [target for operator, target in redirects if ">" in operator]
        if name not in READERS:
            writes += arguments
        for kind, candidates in (("read", reads), ("edit", writes)):
            paths = {path for word in candidates for path in named_paths(word, bases)}
            for rule_kind, label, regexes in rules:
                if rule_kind == kind and any(regex.fullmatch(path) for regex in regexes for path in paths):
                    return label
    return None


def process_info(pid):
    """Return (parent pid, argv) of a process. /bin/ps is setuid, which a build sandbox forbids."""
    try:
        if sys.platform != "darwin":
            with open(f"/proc/{pid}/stat", "rb") as handle:
                parent = int(handle.read().rsplit(b")", 1)[1].split()[1])
            with open(f"/proc/{pid}/cmdline", "rb") as handle:
                return parent, [a.decode(errors="replace") for a in handle.read().split(b"\0") if a]
        libc = ctypes.CDLL(None)
        info = ctypes.create_string_buffer(136)  # struct proc_bsdinfo, pbi_ppid at offset 16
        if libc.proc_pidinfo(pid, 3, ctypes.c_uint64(0), info, len(info)) != len(info):
            return None
        parent = int.from_bytes(info.raw[16:20], sys.byteorder)
        name = (ctypes.c_int * 3)(1, 49, pid)  # CTL_KERN, KERN_PROCARGS2
        buffer = ctypes.create_string_buffer(1 << 20)
        size = ctypes.c_size_t(len(buffer))
        if libc.sysctl(name, 3, buffer, ctypes.byref(size), None, ctypes.c_size_t(0)) != 0:
            return parent, []
        data = buffer.raw[: size.value]
        count = int.from_bytes(data[:4], sys.byteorder)
        strings = data[data.index(b"\0", 4) :].lstrip(b"\0")  # skip the executable path and padding
        return parent, [a.decode(errors="replace") for a in strings.split(b"\0")[:count]]
    except (OSError, ValueError, IndexError, AttributeError):
        return None


def ancestors():
    """Yield (pid, argv) of the parents of this process, nearest first."""
    pid = os.getppid()
    for _ in range(16):
        if pid <= 1:
            return
        entry = process_info(pid)
        if entry is None:
            return
        yield pid, entry[1]
        pid = entry[0]


def flag_values(argv):
    """Yield (flag, value) of the --settings and --disallowedTools flags of a command line."""
    for index, argument in enumerate(argv):
        name, separator, value = argument.partition("=")
        if name == "--settings":
            yield name, value if separator else "".join(argv[index + 1 : index + 2])
        elif name in ("--disallowedTools", "--disallowed-tools"):
            values = [value] if separator else []
            for following in argv[index + 1 :]:
                if following.startswith("-"):
                    break
                values.append(following)
            yield "--disallowedTools", " ".join(values)


def launch_rules(cwd):
    """Yield (root, permissions) of the rules given on the command line of Claude Code."""
    for _, argv in ancestors():
        # The executable, or the script an interpreter runs.
        if not any("claude" in os.path.basename(a) for a in argv[:2]):
            continue
        for flag, value in flag_values(argv):
            if flag == "--settings":
                try:
                    if value.startswith("{"):
                        settings = json.JSONDecoder().raw_decode(value)[0]
                    else:
                        with open(os.path.join(cwd, value), encoding="utf-8") as handle:
                            settings = json.load(handle)
                    yield cwd, settings.get("permissions", {})
                except (OSError, ValueError, AttributeError):
                    raise Refused("cannot read the --settings of Claude Code")
            else:
                if value.count("(") != value.count(")"):
                    raise Refused("cannot read the --disallowedTools of Claude Code")
                rules = re.findall(r"[A-Za-z_]+\((?:[^()]|\([^()]*\))*\)", value)
                rules += re.findall(r"(?:^|[ ,])(Bash)(?=$|[ ,])", value)
                yield cwd, {"deny": rules}


def settings_rules(cwd):
    """Return the Bash patterns and path rules that Claude Code reads besides the managed list."""
    project = os.environ.get("CLAUDE_PROJECT_DIR") or cwd
    config = os.environ.get("CLAUDE_CONFIG_DIR") or os.path.expanduser("~/.claude")
    sources = [(config, os.path.join(config, name)) for name in ("settings.json", "settings.local.json")]
    for root in dict.fromkeys([project, cwd]):
        sources += [(root, os.path.join(root, ".claude", name)) for name in ("settings.json", "settings.local.json")]
    for directory in ("/Library/Application Support/ClaudeCode", "/etc/claude-code"):
        sources.append(("/", os.path.join(directory, "managed-settings.json")))
        drop_ins = os.path.join(directory, "managed-settings.d")
        if os.path.isdir(drop_ins):
            sources += [("/", os.path.join(drop_ins, n)) for n in sorted(os.listdir(drop_ins)) if n.endswith(".json")]
    loaded = list(launch_rules(cwd))
    for root, path in sources:
        try:
            with open(path, encoding="utf-8") as handle:
                loaded.append((root, json.load(handle).get("permissions", {})))
        except (FileNotFoundError, NotADirectoryError):
            continue
        except (OSError, ValueError, AttributeError):
            raise Refused(f"cannot read the permission rules of {path}")
    patterns, paths = [], []
    for root, permissions in loaded:
        try:
            rules = list(permissions.get("deny", [])) + list(permissions.get("ask", []))
        except (AttributeError, TypeError):
            raise Refused("a settings file holds malformed permission rules")
        for rule in rules:
            if not isinstance(rule, str):
                continue
            if rule == "Bash":
                patterns.append("*")
            match = re.fullmatch(r"([A-Za-z]+)\((.*)\)", rule, re.DOTALL)
            if not match:
                continue
            tool, pattern = match.groups()
            if tool == "Bash":
                patterns.append(pattern)
            elif tool in ("Read", "Grep", "Glob"):
                paths.append(("read", rule, path_rule(pattern, root)))
            elif tool in ("Edit", "Write", "MultiEdit", "NotebookEdit"):
                paths.append(("edit", rule, path_rule(pattern, root)))
    return patterns, paths


def nshell_directories():
    """Return the directories the proxies of the agent that called this hook run nshell in."""
    state = os.path.join(os.path.expanduser("~"), PROXY_STATE)
    for pid, _ in ancestors():
        found = []
        for path in glob.glob(os.path.join(glob.escape(state), f"{pid}.*")):
            try:
                os.kill(int(path.rsplit(".", 1)[1]), 0)
                with open(path, encoding="utf-8") as handle:
                    directory = handle.read()
                if os.path.isabs(directory):
                    found.append(os.path.realpath(directory))
            except (OSError, ValueError):
                continue
        if found:
            return found
    return []


def nshell_cwd(cwd):
    directories = set(nshell_directories())
    if len(directories) != 1:
        return UNKNOWN_CWD
    directory = directories.pop()
    return cwd if isinstance(cwd, str) and os.path.realpath(cwd) == directory else directory


def check_directory(command, cwd, background):
    """A command meant for the caller's directory must not run in another one."""
    directories = nshell_directories()
    if directories and all(d == os.path.realpath(cwd) for d in directories):
        return
    match = LEADING_CD.match(command)
    if match and os.path.isdir(next(group for group in match.groups() if group)):
        if not background:
            return
    where = directories[0] if directories else "a directory this hook does not know"
    raise Refused(f"nshell runs in {where}, not in {cwd}; start the input with `cd <absolute path> &&`, without `&`")


def deny(event, command, options):
    cwd = event.get("cwd")
    if not isinstance(cwd, str) or not os.path.isabs(cwd):
        raise Refused("the hook event names no directory")
    shfmt = options[0]
    with open(options[1], encoding="utf-8") as handle:
        patterns = json.load(handle)
    paths = []
    if "--claude-settings" in options[2:]:
        more, paths = settings_rules(cwd)
        patterns += more
    commands, background = parse(shfmt, command)
    rule = denied(command, patterns, commands)
    if rule is not None:
        raise Refused(f"the Bash deny rule `{rule}` also applies to nshell run")
    rule = denied_path(commands, paths, cwd, nshell_directories() if paths else ())
    if rule is not None:
        raise Refused(f"the deny rule `{rule}` also applies to nshell run")
    check_directory(command, cwd, background)


def main(argv):
    mode, rest = argv[0], argv[1:]
    try:
        parsed = read_event()
        if parsed is None:
            return 0
        event, command = parsed
        if mode == "deny":
            deny(event, command, rest)
            return 0
        separator = rest.index("--")
        options, hook = rest[:separator], rest[separator + 1 :]
        event["tool_name"] = "Bash"
        event["tool_input"] = {"command": command}
        if "--nshell-cwd" in options:
            event["cwd"] = nshell_cwd(event.get("cwd"))
        status = subprocess.run(hook, input=json.dumps(event).encode()).returncode
        if mode == "nudge":
            return status
        if status not in (0, 2):
            raise Refused(f"the hook failed with status {status}")
        if status == 2 and "--nshell-cwd" in options and event["cwd"] == UNKNOWN_CWD:
            print(
                "nshell run: this hook does not know the directory. Where the command depends on it, "
                "start with `cd <absolute path> &&`.",
                file=sys.stderr,
            )
        return status
    except Refused as refusal:
        if mode == "nudge":
            return 0
        print(f"nshell run blocked: {refusal}.", file=sys.stderr)
        return 2


if __name__ == "__main__":
    try:
        sys.exit(main(sys.argv[1:]))
    except Exception as error:  # a crashed gate must not let the command through
        print(f"nshell run blocked: the adapter failed ({type(error).__name__}).", file=sys.stderr)
        sys.exit(0 if sys.argv[1:2] == ["nudge"] else 2)
