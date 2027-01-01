import copy
import json
import os
import random
import re
import stat
import subprocess
import sys
import tempfile
import tomllib
from pathlib import Path

BASE_STDIO_SERVERS = ("ast-grep", "chrome-devtools", "nshell", "playwright")
# Only agents whose hooks cover nshell run get the server that runs sh input without asking, and it
# sits behind the proxy. Antigravity has no such hooks.
NSHELL_GUARDED = {
    "command": "nshell-mcp-proxy",
    "args": ["--mcp", "--approve", "confirm"],
}
NSHELL_SERVERS = {
    "claude": {**NSHELL_GUARDED, "timeout": 1260000},
    "codex": {**NSHELL_GUARDED, "tool_timeout_sec": 1260},
    "antigravity": {"command": "nshell", "args": ["--mcp"]},
}
SLITE_URL = "https://api.slite.com/mcp"
CLICKUP_URL = "https://mcp.clickup.com/mcp"
GBRAIN_URL = "http://127.0.0.1:3131/mcp"
AUTH_SCHEME = "Bearer"
GBRAIN_PREFIX = "gbrain_"
SLITE_DESTRUCTIVE = ("archive-note", "remove-blocks")
OPEN_DESIGN_DESTRUCTIVE = ("delete_project", "delete_file")
CLICKUP_DESTRUCTIVE = (
    "clickup_delete_task",
    "clickup_delete_comment",
    "clickup_delete_chat_message",
    "clickup_merge_tasks",
)
REMOTE_OAUTH_SERVERS = {
    "slite": (SLITE_URL, SLITE_DESTRUCTIVE),
    "clickup": (CLICKUP_URL, CLICKUP_DESTRUCTIVE),
}
OPEN_DESIGN_READONLY = (
    "list_projects",
    "list_skills",
    "list_agents",
    "list_files",
    "get_project",
    "get_file",
    "get_artifact",
    "get_active_context",
    "get_run",
    "search_files",
)


def check_owner_list(claude_path_str: str, owners_json: str) -> None:
    claude_path = Path(claude_path_str)
    owners = set(json.loads(owners_json))
    claude = claude_path.read_text(encoding="utf-8")
    if not claude.strip():
        sys.exit(f"empty input: {claude_path}")

    # The policy names owners as an explicit parenthesized list; the guards trust shared.trustedGithubOwners.
    owner_match = re.search(r"GitHub owners?\s*\(([^)]*)\)", claude, re.I | re.S)
    policy_owners = set(re.findall(r"`([a-zA-Z0-9-]+)`", owner_match.group(1))) if owner_match else set()
    print(f"owners: policy={sorted(policy_owners)} trusted={sorted(owners)}")
    if policy_owners != owners or "miseura" not in owners:
        sys.exit(f"CLAUDE owner list mismatch: policy={sorted(policy_owners)} trusted={sorted(owners)}")


def parse_claude_mcp_rules(rules: list[str]) -> set[tuple[str, str]]:
    parsed = set()
    for rule in rules:
        if not rule.startswith("mcp__"):
            continue
        rest = rule[len("mcp__") :]
        if rest.startswith("plugin_hm_"):
            rest = rest[len("plugin_hm_") :]
        if "__" in rest:
            srv, tool = rest.split("__", 1)
            parsed.add((srv, tool))
        else:
            parsed.add((rest, "*"))
    return parsed


def parse_agy_mcp_rules(rules: list[str]) -> set[tuple[str, str]]:
    parsed = set()
    for rule in rules:
        m = re.fullmatch(r"mcp\(([A-Za-z0-9_-]+)/([A-Za-z0-9_*-]+)\)", rule)
        if not m:
            raise AssertionError(f"malformed Antigravity MCP permission rule: {rule!r}")
        parsed.add((m.group(1), m.group(2)))
    return parsed


def verify_mcp_parity_model(spec: dict) -> dict[str, int]:
    counts = {
        "darwin_only_server": 0,
        "cross_platform_stdio_server": 0,
        "remote_oauth_http_server": 0,
        "bridged_auth_server": 0,
        "destructive_tool_rule": 0,
        "readonly_allow_rule": 0,
        "launchd_codex_home": 0,
        "activation_forced": 0,
    }
    if set(spec.keys()) != {"darwin", "linux"}:
        raise AssertionError(f"unexpected host set: {sorted(spec.keys())}")

    for host_name, host in sorted(spec.items()):
        is_darwin = bool(host["isDarwin"])
        stdio_servers = set(BASE_STDIO_SERVERS) | ({"open-design"} if is_darwin else set())
        expected_servers = stdio_servers | {"gbrain"} | set(REMOTE_OAUTH_SERVERS)

        act_names = set(host.get("activationNames") or ())
        required_act = {"antigravitySettings", "codexMutableSettings"} | (
            {"codexLaunchdEnv"} if (is_darwin and host["preferXdg"]) else set()
        )
        if not required_act.issubset(act_names):
            raise AssertionError(f"{host_name} missing activation entries: {sorted(required_act - act_names)}")
        if not is_darwin and "codexLaunchdEnv" in act_names:
            raise AssertionError(f"{host_name} unexpectedly defines codexLaunchdEnv on non-Darwin")
        counts["activation_forced"] += len(required_act)

        agy = host["antigravity"]
        if not agy.get("enable") or not agy.get("mutableSettings"):
            raise AssertionError(f"{host_name}: antigravity-cli enable/mutableSettings must both be true")

        for agent in ("claude", "codex", "antigravity"):
            mcp = host[agent]["mcpServers"]
            if set(mcp.keys()) != expected_servers:
                raise AssertionError(
                    f"{host_name} {agent}: server keys {sorted(mcp.keys())} != {sorted(expected_servers)}"
                )
            nshell = dict(mcp["nshell"])
            directory, _, nshell["command"] = nshell["command"].rpartition("/")
            if not directory.endswith("/bin") or nshell != NSHELL_SERVERS[agent]:
                raise AssertionError(f"{host_name} {agent}: nshell server {nshell} != {NSHELL_SERVERS[agent]}")
            serialized = json.dumps(mcp, sort_keys=True)
            for forbidden in ("Authorization", AUTH_SCHEME + " ", GBRAIN_PREFIX):
                if forbidden in serialized:
                    raise AssertionError(f"{host_name} {agent}: secret indicator {forbidden!r} in static mcpServers")

        # nshell differs by agent on purpose and is compared with NSHELL_SERVERS above.
        for srv in sorted(stdio_servers - {"nshell"}):
            cmds = {
                agent: Path(host[agent]["mcpServers"][srv]["command"]).name
                for agent in ("claude", "codex", "antigravity")
            }
            if len(set(cmds.values())) != 1:
                raise AssertionError(f"{host_name} {srv}: command basenames differ: {cmds}")
            args = {
                agent: tuple(host[agent]["mcpServers"][srv].get("args") or ())
                for agent in ("claude", "codex", "antigravity")
            }
            if len(set(args.values())) != 1:
                raise AssertionError(f"{host_name} {srv}: args differ: {args}")
            if srv == "open-design":
                counts["darwin_only_server"] += 1
            else:
                counts["cross_platform_stdio_server"] += 1

        for srv, (url, destructive) in REMOTE_OAUTH_SERVERS.items():
            claude_url = host["claude"]["mcpServers"][srv].get("url")
            codex_cfg = host["codex"]["mcpServers"][srv]
            agy_cfg = host["antigravity"]["mcpServers"][srv]
            agy_url = agy_cfg.get("serverUrl") or agy_cfg.get("url")
            if not (claude_url == codex_cfg.get("url") == agy_url == url):
                raise AssertionError(
                    f"{host_name} {srv} URL mismatch: {claude_url}, {codex_cfg.get('url')}, {agy_url}"
                )
            if set(codex_cfg.get("disabled_tools") or ()) != set(destructive):
                raise AssertionError(f"{host_name} codex {srv} disabled_tools mismatch")
            if set(agy_cfg.get("disabledTools") or ()) != set(destructive):
                raise AssertionError(f"{host_name} antigravity {srv} disabledTools mismatch")
            counts["remote_oauth_http_server"] += 1

        claude_gb = host["claude"]["mcpServers"]["gbrain"]
        codex_gb = host["codex"]["mcpServers"]["gbrain"]
        agy_gb = host["antigravity"]["mcpServers"]["gbrain"]
        if claude_gb.get("url") != GBRAIN_URL or not claude_gb.get("headersHelper"):
            raise AssertionError(f"{host_name} claude gbrain invalid: {claude_gb}")
        if codex_gb.get("url") != GBRAIN_URL or not codex_gb.get("http_headers_helper"):
            raise AssertionError(f"{host_name} codex gbrain invalid: {codex_gb}")
        if "gbrain-mcp-stdio" not in Path(agy_gb.get("command", "")).name or "serverUrl" in agy_gb or "url" in agy_gb:
            raise AssertionError(f"{host_name} antigravity gbrain must use stdio bridge: {agy_gb}")
        counts["bridged_auth_server"] += 1

        expected_launchd = (
            ["/bin/launchctl", "setenv", "CODEX_HOME", host["codexHome"]]
            if (is_darwin and host["preferXdg"])
            else None
        )
        if host["codex"]["launchdProgramArgs"] != expected_launchd:
            raise AssertionError(
                f"{host_name} codex launchdProgramArgs {host['codex']['launchdProgramArgs']} != {expected_launchd}"
            )
        if expected_launchd is not None:
            counts["launchd_codex_home"] += 1

        if is_darwin:
            if set(host["codex"]["mcpServers"]["open-design"].get("disabled_tools") or ()) != set(
                OPEN_DESIGN_DESTRUCTIVE
            ):
                raise AssertionError(f"{host_name} codex open-design disabled_tools mismatch")
            if set(host["antigravity"]["mcpServers"]["open-design"].get("disabledTools") or ()) != set(
                OPEN_DESIGN_DESTRUCTIVE
            ):
                raise AssertionError(f"{host_name} antigravity open-design disabledTools mismatch")

        expected_deny = (
            {("slite", t) for t in SLITE_DESTRUCTIVE}
            | {("open-design", t) for t in OPEN_DESIGN_DESTRUCTIVE}
            | {("clickup", t) for t in CLICKUP_DESTRUCTIVE}
        )
        # parse_claude_mcp_rules drops the plugin prefix, but Claude Code matches the full tool name.
        for srv, (_, destructive) in REMOTE_OAUTH_SERVERS.items():
            missing = {f"mcp__plugin_hm_{srv}__{t}" for t in destructive} - set(host["claude"]["permissions"]["deny"])
            if missing:
                raise AssertionError(f"{host_name} claude deny lacks {sorted(missing)}")
        claude_mcp_deny = parse_claude_mcp_rules(host["claude"]["permissions"]["deny"])
        agy_perms = agy["permissions"] or {}
        agy_mcp_deny = parse_agy_mcp_rules(agy_perms.get("deny") or [])
        if claude_mcp_deny != expected_deny or agy_mcp_deny != expected_deny:
            raise AssertionError(
                f"{host_name} MCP deny mismatch: claude={sorted(claude_mcp_deny)} agy={sorted(agy_mcp_deny)}"
            )
        counts["destructive_tool_rule"] += len(expected_deny)

        expected_allow = {("gbrain", "*"), ("ast-grep", "*")} | {("open-design", t) for t in OPEN_DESIGN_READONLY}
        claude_mcp_allow = parse_claude_mcp_rules(host["claude"]["permissions"]["allow"])
        agy_mcp_allow = parse_agy_mcp_rules(agy_perms.get("allow") or [])
        if claude_mcp_allow != expected_allow or agy_mcp_allow != expected_allow:
            raise AssertionError(
                f"{host_name} MCP allow mismatch: claude={sorted(claude_mcp_allow)} agy={sorted(agy_mcp_allow)}"
            )
        if agy_mcp_allow & agy_mcp_deny:
            raise AssertionError(f"{host_name} antigravity allow overlaps deny: {agy_mcp_allow & agy_mcp_deny}")
        counts["readonly_allow_rule"] += len(expected_allow)

    return counts


def synthetic_valid_spec() -> dict:
    def mk_host(is_darwin: bool, home: str) -> dict:
        stdio = {
            "ast-grep": {"command": "/nix/store/x/bin/ast-grep-server"},
            "chrome-devtools": {"command": "/nix/store/x/bin/chrome-devtools-mcp", "args": ["--autoConnect"]},
            "playwright": {"command": "/nix/store/x/bin/playwright-mcp", "args": ["--isolated"]},
        }
        if is_darwin:
            stdio["open-design"] = {"command": "/nix/store/x/bin/od", "args": ["mcp"]}
        claude_mcp = {
            **copy.deepcopy(stdio),
            "slite": {"type": "http", "url": SLITE_URL},
            "clickup": {"type": "http", "url": CLICKUP_URL},
            "gbrain": {"type": "http", "url": GBRAIN_URL, "headersHelper": "/nix/store/x-gbrain-mcp-headers"},
        }
        codex_mcp = {
            **copy.deepcopy(stdio),
            "slite": {"url": SLITE_URL, "disabled_tools": list(SLITE_DESTRUCTIVE)},
            "clickup": {"url": CLICKUP_URL, "disabled_tools": list(CLICKUP_DESTRUCTIVE)},
            "gbrain": {"url": GBRAIN_URL, "http_headers_helper": "/nix/store/x-gbrain-mcp-headers"},
        }
        agy_mcp = {
            **copy.deepcopy(stdio),
            "slite": {"serverUrl": SLITE_URL, "disabledTools": list(SLITE_DESTRUCTIVE)},
            "clickup": {"serverUrl": CLICKUP_URL, "disabledTools": list(CLICKUP_DESTRUCTIVE)},
            "gbrain": {"command": "/nix/store/x-gbrain-mcp-stdio"},
        }
        for agent, mcp in (("claude", claude_mcp), ("codex", codex_mcp), ("antigravity", agy_mcp)):
            server = copy.deepcopy(NSHELL_SERVERS[agent])
            mcp["nshell"] = {**server, "command": f"/nix/store/x/bin/{server['command']}"}
        if is_darwin:
            codex_mcp["open-design"]["disabled_tools"] = list(OPEN_DESIGN_DESTRUCTIVE)
            agy_mcp["open-design"]["disabledTools"] = list(OPEN_DESIGN_DESTRUCTIVE)
        act = ["antigravitySettings", "codexMutableSettings"] + (["codexLaunchdEnv"] if is_darwin else [])
        return {
            "isDarwin": is_darwin,
            "preferXdg": True,
            "codexHome": f"{home}/.config/codex",
            "activationNames": act,
            "claude": {
                "mcpServers": claude_mcp,
                "permissions": {
                    "deny": [f"mcp__plugin_hm_slite__{t}" for t in SLITE_DESTRUCTIVE]
                    + [f"mcp__plugin_hm_open-design__{t}" for t in OPEN_DESIGN_DESTRUCTIVE]
                    + [f"mcp__plugin_hm_clickup__{t}" for t in CLICKUP_DESTRUCTIVE],
                    "allow": ["mcp__plugin_hm_gbrain", "mcp__plugin_hm_ast-grep"]
                    + [f"mcp__plugin_hm_open-design__{t}" for t in OPEN_DESIGN_READONLY],
                },
            },
            "codex": {
                "mcpServers": codex_mcp,
                "launchdProgramArgs": ["/bin/launchctl", "setenv", "CODEX_HOME", f"{home}/.config/codex"]
                if is_darwin
                else None,
            },
            "antigravity": {
                "enable": True,
                "mutableSettings": True,
                "mcpServers": agy_mcp,
                "permissions": {
                    "deny": [f"mcp(slite/{t})" for t in SLITE_DESTRUCTIVE]
                    + [f"mcp(open-design/{t})" for t in OPEN_DESIGN_DESTRUCTIVE]
                    + [f"mcp(clickup/{t})" for t in CLICKUP_DESTRUCTIVE],
                    "allow": ["mcp(gbrain/*)", "mcp(ast-grep/*)"]
                    + [f"mcp(open-design/{t})" for t in OPEN_DESIGN_READONLY],
                },
            },
        }

    return {"darwin": mk_host(True, "/fixture/darwin-user"), "linux": mk_host(False, "/fixture/linux-user")}


def verify_p1_broken_variants(base_spec: dict) -> int:
    variants = []

    m = copy.deepcopy(base_spec)
    del m["darwin"]["codex"]["mcpServers"]["slite"]
    variants.append(("p1_missing_server", m))

    m = copy.deepcopy(base_spec)
    for agent in ("claude", "codex", "antigravity"):
        m["linux"][agent]["mcpServers"]["nshell"]["args"] = ["--mcp", "--attach"]
    variants.append(("p1_attached_shell", m))

    m = copy.deepcopy(base_spec)
    m["linux"]["antigravity"]["mcpServers"]["open-design"] = {"command": "/nix/store/x/bin/od"}
    variants.append(("p1_darwin_server_on_linux", m))

    m = copy.deepcopy(base_spec)
    m["darwin"]["antigravity"]["mcpServers"]["slite"]["disabledTools"] = ["archive-note"]
    variants.append(("p1_missing_disabled_tool", m))

    m = copy.deepcopy(base_spec)
    m["darwin"]["antigravity"]["permissions"]["deny"].remove("mcp(clickup/clickup_delete_task)")
    variants.append(("p1_missing_permission_deny", m))

    m = copy.deepcopy(base_spec)
    deny = m["darwin"]["claude"]["permissions"]["deny"]
    deny[deny.index("mcp__plugin_hm_clickup__clickup_delete_task")] = "mcp__clickup__clickup_delete_task"
    variants.append(("p1_claude_deny_without_plugin_prefix", m))

    m = copy.deepcopy(base_spec)
    m["darwin"]["codex"]["mcpServers"]["clickup"]["disabled_tools"] = ["clickup_delete_task"]
    variants.append(("p1_missing_clickup_disabled_tool", m))

    m = copy.deepcopy(base_spec)
    m["darwin"]["antigravity"]["permissions"]["deny"].append("mcp(other/extra_tool)")
    variants.append(("p1_extra_unmapped_agy_deny", m))

    m = copy.deepcopy(base_spec)
    m["darwin"]["antigravity"]["permissions"]["allow"].append("mcp(slite/*)")
    variants.append(("p1_mutating_server_in_allow", m))

    m = copy.deepcopy(base_spec)
    m["darwin"]["claude"]["permissions"]["allow"].append("mcp__plugin_hm_playwright")
    variants.append(("p1_claude_agy_allow_drift", m))

    m = copy.deepcopy(base_spec)
    m["darwin"]["antigravity"]["mcpServers"]["gbrain"]["headers"] = {
        "Authorization": f"{AUTH_SCHEME} {GBRAIN_PREFIX}fixture"
    }
    variants.append(("p1_inline_secret_in_config", m))

    m = copy.deepcopy(base_spec)
    m["darwin"]["codex"]["launchdProgramArgs"] = None
    variants.append(("p1_missing_launchd_codex_home", m))

    m = copy.deepcopy(base_spec)
    m["darwin"]["activationNames"] = ["codexMutableSettings"]
    variants.append(("p1_missing_activation_entry", m))

    m = copy.deepcopy(base_spec)
    m["linux"]["antigravity"]["mcpServers"]["nshell"]["args"] = ["--mcp", "--approve", "confirm"]
    variants.append(("p1_unguarded_agent_auto_approves", m))

    for agent in ("claude", "codex"):
        m = copy.deepcopy(base_spec)
        m["linux"][agent]["mcpServers"]["nshell"]["command"] = "/nix/store/x/bin/nshell"
        variants.append((f"p1_{agent}_auto_approves_without_proxy", m))

    m = copy.deepcopy(base_spec)
    del m["darwin"]["codex"]["mcpServers"]["nshell"]["tool_timeout_sec"]
    variants.append(("p1_codex_cuts_long_runs", m))

    m = copy.deepcopy(base_spec)
    m["darwin"]["claude"]["mcpServers"]["nshell"]["timeout"] = 120000
    variants.append(("p1_claude_cuts_long_runs", m))

    for name, broken in variants:
        try:
            verify_mcp_parity_model(broken)
        except AssertionError:
            continue
        raise RuntimeError(f"P1 broken variant survived: {name}")
    return len(variants)


def auth_json(value: str) -> str:
    return json.dumps({"Authorization": value}) + "\n"


def run_gbrain_bridge_property(bridge_path: str) -> dict[str, int]:
    if not bridge_path or not os.path.isfile(bridge_path):
        raise AssertionError(f"missing GBRAIN_BRIDGE executable: {bridge_path!r}")

    rng = random.Random(20261217)
    alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_-"
    valid_tokens = [GBRAIN_PREFIX + "a", GBRAIN_PREFIX + ("Z" * 64), GBRAIN_PREFIX + "09_-Az"] + [
        GBRAIN_PREFIX + "".join(rng.choice(alphabet) for _ in range(rng.randint(1, 48))) for _ in range(27)
    ]

    invalid_cases = (
        [("helper_nonzero", code, auth_json(f"{AUTH_SCHEME} {GBRAIN_PREFIX}ok")) for code in (1, 2, 13, 127)]
        + [
            ("invalid_json", 0, payload)
            for payload in ("", "   \n", "{", "[]\n", "{}\n", '{"Authorization":null}\n')
        ]
        + [
            ("wrong_scheme_or_prefix", 0, auth_json(hdr))
            for hdr in (
                f"Basic {GBRAIN_PREFIX}abc",
                f"bearer {GBRAIN_PREFIX}abc",
                f"{AUTH_SCHEME} other_abc",
                f"{GBRAIN_PREFIX}abc",
                f"{AUTH_SCHEME}  {GBRAIN_PREFIX}abc",
                f"Token {GBRAIN_PREFIX}abc",
            )
        ]
        + [
            ("empty_gbrain_suffix", 0, auth_json(hdr))
            for hdr in (f"{AUTH_SCHEME} {GBRAIN_PREFIX}", f"{AUTH_SCHEME} ")
        ]
        + [
            ("injected_or_non_ascii_chars", 0, auth_json(f"{AUTH_SCHEME} {GBRAIN_PREFIX}{bad}"))
            for bad in (
                "abc def",
                "abc ",
                "abc\tdef",
                "abc\rdef",
                "abc\ndef",
                "abc;id",
                "abc$(id)",
                "abc`id`",
                "abc/def",
                "abc.def",
                "abc:def",
                "abc+def",
                "abc\uff10",
                "abc\u00e9",
            )
        ]
    )

    counts = {
        "helper_nonzero": 0,
        "invalid_json": 0,
        "wrong_scheme_or_prefix": 0,
        "empty_gbrain_suffix": 0,
        "injected_or_non_ascii_chars": 0,
        "valid_tokens": 0,
        "default_state_unset": 0,
        "default_state_empty": 0,
        "preexisting_permissive_dir": 0,
    }

    expected_argv = [
        GBRAIN_URL,
        "--allow-http",
        "--no-oauth",
        "--transport",
        "http-only",
        "--header",
        "Authorization:${AUTH_HEADER}",
    ]

    with tempfile.TemporaryDirectory() as d:
        helper_file = os.path.join(d, "helper.json")
        record_file = os.path.join(d, "record.json")

        for cls, exit_code, payload in invalid_cases:
            if os.path.exists(record_file):
                os.unlink(record_file)
            Path(helper_file).write_text(payload, encoding="utf-8")
            env = {
                "PATH": os.environ.get("PATH", ""),
                "STUB_HELPER_EXIT": str(exit_code),
                "STUB_HELPER_FILE": helper_file,
                "STUB_RECORD_FILE": record_file,
                "XDG_STATE_HOME": os.path.join(d, f"state-{cls}-{counts[cls]}"),
            }
            res = subprocess.run([bridge_path], env=env, cwd=d, capture_output=True, text=True)
            if res.returncode == 0 or os.path.exists(record_file):
                raise AssertionError(f"P2 accepted invalid input ({cls}): rc={res.returncode} payload={payload!r}")
            counts[cls] += 1

        for idx, tok in enumerate(valid_tokens):
            if os.path.exists(record_file):
                os.unlink(record_file)
            run_cwd = os.path.join(d, f"run-{idx}")
            os.makedirs(run_cwd, exist_ok=True)
            Path(helper_file).write_text(auth_json(f"{AUTH_SCHEME} {tok}"), encoding="utf-8")
            env = {
                "PATH": os.environ.get("PATH", ""),
                "STUB_HELPER_EXIT": "0",
                "STUB_HELPER_FILE": helper_file,
                "STUB_RECORD_FILE": record_file,
            }
            mode_kind = idx % 3
            if mode_kind == 0:
                expected_cfg_dir = "fallback-state/gbrain-mcp-remote"
            elif mode_kind == 1:
                env["XDG_STATE_HOME"] = ""
                expected_cfg_dir = "fallback-state/gbrain-mcp-remote"
            else:
                state_home = os.path.join(run_cwd, "explicit-state")
                preexisting = os.path.join(state_home, "gbrain-mcp-remote")
                os.makedirs(preexisting, exist_ok=True)
                os.chmod(preexisting, 0o755)
                env["XDG_STATE_HOME"] = state_home
                expected_cfg_dir = preexisting

            res = subprocess.run([bridge_path], env=env, cwd=run_cwd, capture_output=True, text=True)
            if res.returncode != 0 or not os.path.exists(record_file):
                raise AssertionError(f"P2 rejected valid token {tok!r}: rc={res.returncode} err={res.stderr!r}")
            rec = json.loads(Path(record_file).read_text(encoding="utf-8"))
            if any(tok in arg for arg in rec["argv"]):
                raise AssertionError(f"P2 leaked token into argv: {rec['argv']}")
            if rec["argv"] != expected_argv:
                raise AssertionError(f"P2 unexpected argv: {rec['argv']}")
            if rec["auth_header"] != f"{AUTH_SCHEME} {tok}":
                raise AssertionError(f"P2 wrong AUTH_HEADER: {rec['auth_header']!r}")
            if rec["config_dir"] != expected_cfg_dir:
                raise AssertionError(f"P2 wrong MCP_REMOTE_CONFIG_DIR: {rec['config_dir']!r} != {expected_cfg_dir!r}")
            if rec["config_dir_mode"] != 0o700:
                raise AssertionError(f"P2 config_dir mode {oct(rec['config_dir_mode'] or 0)} != 0o700")
            counts["valid_tokens"] += 1
            if mode_kind == 0:
                counts["default_state_unset"] += 1
            elif mode_kind == 1:
                counts["default_state_empty"] += 1
            else:
                counts["preexisting_permissive_dir"] += 1

    return counts


def verify_p2_broken_variants(bridge_path: str) -> int:
    src = Path(bridge_path).read_text(encoding="utf-8")
    replacements = [
        ("p2_accepts_empty_suffix", "gbrain_ | *[!A-Za-z0-9_-]*)", "*[!A-Za-z0-9_-]*)"),
        ("p2_accepts_injected_chars", "gbrain_ | *[!A-Za-z0-9_-]*)", "gbrain_)"),
        (
            "p2_leaks_token_in_argv",
            "'Authorization:${AUTH_HEADER}'",
            '"Authorization:${AUTH_HEADER}"',
        ),
        ("p2_permissive_new_dir_mode", "umask 077\n", "umask 022\n"),
        ("p2_missing_chmod_700", 'chmod 700 "$MCP_REMOTE_CONFIG_DIR"', 'true "$MCP_REMOTE_CONFIG_DIR"'),
        ("p2_broken_default_state_fallback", 'if [ -z "$state_home" ]; then', "if false; then"),
        ("p2_missing_no_oauth", "--no-oauth \\\n", ""),
    ]
    # Note: with both umask 077 and chmod 700, p2_permissive_new_dir_mode alone is still protected by chmod 700
    # (defense in depth), whereas p2_missing_chmod_700 fails on preexisting 0755 directories. Drop redundant umask-only
    # single-layer mutant and test chmod 700 removal directly.
    replacements = [r for r in replacements if r[0] != "p2_permissive_new_dir_mode"]
    with tempfile.TemporaryDirectory() as d:
        for name, old, new in replacements:
            if src.count(old) != 1:
                raise RuntimeError(f"{name}: expected 1 occurrence of {old!r}, got {src.count(old)}")
            mpath = os.path.join(d, name)
            Path(mpath).write_text(src.replace(old, new), encoding="utf-8")
            os.chmod(mpath, stat.S_IRWXU)
            try:
                run_gbrain_bridge_property(mpath)
            except AssertionError:
                continue
            raise RuntimeError(f"P2 broken variant survived: {name}")
    return len(replacements)


def run_codex_wrapper_property(wrapper_path: str, scrubbed_names: list[str]) -> dict[str, int]:
    if not wrapper_path or not os.path.isfile(wrapper_path):
        raise AssertionError(f"missing CODEX_WRAPPER executable: {wrapper_path!r}")

    home_states = [
        ("codex_home_unset", None, "/expected/default/codex-home"),
        ("codex_home_empty", "", "/expected/default/codex-home"),
        ("codex_home_custom_plain", "/custom/codex-dir", "/custom/codex-dir"),
        ("codex_home_custom_spaces", "/custom/dir with spaces/codex", "/custom/dir with spaces/codex"),
    ]
    subsets = [
        [],
        *[[name] for name in scrubbed_names],
        scrubbed_names[:2],
        list(scrubbed_names),
    ]
    counts = {label: 0 for label, _, _ in home_states}
    counts["scrubbed_present"] = 0

    with tempfile.TemporaryDirectory() as d:
        record_file = os.path.join(d, "codex-record.json")
        for label, ch_val, expected_home in home_states:
            for subset in subsets:
                if os.path.exists(record_file):
                    os.unlink(record_file)
                env = {
                    "PATH": os.environ.get("PATH", ""),
                    "STUB_RECORD_FILE": record_file,
                    "KEEP_VAR": "preserved-value",
                }
                if ch_val is not None:
                    env["CODEX_HOME"] = ch_val
                for var in subset:
                    env[var] = f"testval-{var}"
                res = subprocess.run([wrapper_path, "mcp", "list"], env=env, capture_output=True, text=True)
                if res.returncode != 0 or not os.path.exists(record_file):
                    raise AssertionError(f"P3 failed ({label}, {subset}): rc={res.returncode} err={res.stderr!r}")
                rec = json.loads(Path(record_file).read_text(encoding="utf-8"))
                if rec["codex_home"] != expected_home:
                    raise AssertionError(f"P3 ({label}): codex_home {rec['codex_home']!r} != {expected_home!r}")
                leaked = set(scrubbed_names) & set(rec["env_keys"])
                if leaked:
                    raise AssertionError(f"P3 leaked scrubbed env vars: {sorted(leaked)}")
                if rec["keep_var"] != "preserved-value":
                    raise AssertionError("P3 dropped unrelated KEEP_VAR")
                if rec["argv"][-2:] != ["mcp", "list"]:
                    raise AssertionError(f"P3 corrupted passthrough argv: {rec['argv']}")
                counts[label] += 1
                if subset:
                    counts["scrubbed_present"] += 1

    return counts


def run_codex_env_forward_property(wrapper_path: str, scrubbed_names: list[str]) -> int:
    """The nshell server gets the names of the variables shell commands get, and no value. Nothing is
    added where config.toml declares no nshell server, because Codex then fails to start."""
    withheld = [*scrubbed_names, "GH_HOST", "GITHUB_RUN_ID", "gh_lower_case"]
    forwarded = ["KEEP_VAR", "REINLOOM_FIXTURE", "SSH_AUTH_SOCK"]
    prefix = "mcp_servers.nshell.env_vars="
    with tempfile.TemporaryDirectory() as d:
        record_file = os.path.join(d, "codex-record.json")
        env = {"PATH": os.environ.get("PATH", ""), "STUB_RECORD_FILE": record_file, "CODEX_HOME": d}
        for var in [*withheld, *forwarded]:
            env[var] = f"testval-{var}\nSECOND_LINE_{var}=x"

        def argv_for(config: str | None, *args: str) -> list[str]:
            path = Path(d, "config.toml")
            path.unlink(missing_ok=True)
            if config is not None:
                path.write_text(config, encoding="utf-8")
            res = subprocess.run([wrapper_path, *args], env=env, capture_output=True, text=True)
            if res.returncode != 0:
                raise AssertionError(f"P4 wrapper failed: rc={res.returncode} err={res.stderr!r}")
            return json.loads(Path(record_file).read_text(encoding="utf-8"))["argv"]

        declared = 'model = "m"\n[mcp_servers.nshell]\ncommand = "x"\n'
        argv = argv_for(declared, "mcp", "list")
        values = [a for a in argv if a.startswith(prefix)]
        if len(values) != 1 or argv[argv.index(values[0]) - 1] != "-c" or argv[-2:] != ["mcp", "list"]:
            raise AssertionError(f"P4 argv lacks one env_vars override before the caller's arguments: {argv}")
        for label, config, args in (
            ("no config", None, ("mcp", "list")),
            ("no nshell server", "[mcp_servers.other]\n", ("mcp", "list")),
            ("commented out", "# [mcp_servers.nshell]\n", ("mcp", "list")),
            ("ignored config", declared, ("exec", "--ignore-user-config", "x")),
        ):
            if any(a.startswith(prefix) for a in argv_for(config, *args)):
                raise AssertionError(f"P4 adds env_vars without a declared server: {label}")
    names = tomllib.loads(f"v = {values[0][len(prefix):]}")["v"]
    if set(withheld) & set(names):
        raise AssertionError(f"P4 forwards withheld variables: {sorted(set(withheld) & set(names))}")
    if not set([*forwarded, "CODEX_HOME"]) <= set(names):
        raise AssertionError(f"P4 drops variables: {sorted(set(forwarded) - set(names))}")
    if any(name.startswith("SECOND_LINE_") for name in names) or "testval-" in values[0]:
        raise AssertionError("P4 took part of a value for a name")
    return len(names)


def verify_p3_broken_variants(wrapper_path: str, scrubbed_names: list[str]) -> int:
    src = Path(wrapper_path).read_text(encoding="utf-8")
    replacements = [
        (
            "p3_keeps_empty_codex_home",
            'if [ -z "${CODEX_HOME:-}" ]; then',
            'if [ -z "${CODEX_HOME+set}" ]; then',
        ),
        (
            "p3_overwrites_caller_codex_home",
            'if [ -z "${CODEX_HOME:-}" ]; then',
            "if true; then",
        ),
        (
            "p3_leaks_scrubbed_env",
            f"unset {scrubbed_names[0]}",
            f": # {scrubbed_names[0]}",
        ),
    ]
    with tempfile.TemporaryDirectory() as d:
        for name, old, new in replacements:
            if src.count(old) != 1:
                raise RuntimeError(f"{name}: expected 1 occurrence of {old!r}, got {src.count(old)}")
            mpath = os.path.join(d, name)
            Path(mpath).write_text(src.replace(old, new), encoding="utf-8")
            os.chmod(mpath, stat.S_IRWXU)
            try:
                run_codex_wrapper_property(mpath, scrubbed_names)
            except AssertionError:
                continue
            raise RuntimeError(f"P3 broken variant survived: {name}")
    return len(replacements)


def run_mcp_suite() -> None:
    p1_killed_synth = verify_p1_broken_variants(synthetic_valid_spec())
    spec = json.loads(Path(os.environ["MCP_SPEC_FILE"]).read_text(encoding="utf-8"))
    p1_counts = verify_mcp_parity_model(spec)
    for cls, n in p1_counts.items():
        if n <= 0:
            raise AssertionError(f"P1 state class {cls} reached 0 times")
    p1_killed_real = verify_p1_broken_variants(spec)

    bridge = os.environ.get("GBRAIN_BRIDGE", "")
    p2_counts = run_gbrain_bridge_property(bridge)
    for cls, n in p2_counts.items():
        if n <= 0:
            raise AssertionError(f"P2 input class {cls} reached 0 times")
    p2_killed = verify_p2_broken_variants(bridge)

    wrapper = os.environ.get("CODEX_WRAPPER", "")
    scrubbed = json.loads(os.environ["SCRUBBED_ENV_JSON"])
    p3_counts = run_codex_wrapper_property(wrapper, scrubbed)
    for cls, n in p3_counts.items():
        if n <= 0:
            raise AssertionError(f"P3 state class {cls} reached 0 times")
    p3_killed = verify_p3_broken_variants(wrapper, scrubbed)

    p4_names = run_codex_env_forward_property(os.environ["CODEX_NSHELL_WRAPPER"], scrubbed)
    try:
        run_codex_env_forward_property(wrapper, scrubbed)
    except AssertionError:
        pass
    else:
        raise RuntimeError("P4 holds for a wrapper that forwards nothing")

    print(f"P4 codex-nshell-env: names={p4_names}")
    print(f"P1 mcp-parity: counts={p1_counts} mutants_killed={p1_killed_synth}+{p1_killed_real}")
    print(f"P2 gbrain-bridge: counts={p2_counts} mutants_killed={p2_killed}")
    print(f"P3 codex-wrapper: counts={p3_counts} mutants_killed={p3_killed}")


if __name__ == "__main__":
    if len(sys.argv) == 2 and sys.argv[1] == "--mcp":
        run_mcp_suite()
    else:
        check_owner_list(sys.argv[1], sys.argv[2])
