import json
import os
from pathlib import Path
import subprocess
import tempfile

here = Path(__file__).resolve().parent
hook = Path(os.environ.get("EVALUATOR_HOOK", here / "../guard-evaluator.sh"))
cases_path = Path(os.environ.get("CASES_FILE", here / "cases.jsonl"))
source = hook.read_text()
cases = {}
for line in cases_path.read_text().splitlines():
    if line and not line.startswith("#"):
        case = json.loads(line)
        cases[case["id"]] = case


def replace_once(old, new):
    if source.count(old) != 1:
        raise RuntimeError(f"mutation target occurs {source.count(old)} times: {old}")
    return source.replace(old, new, 1)


def event_for(case, command):
    if "raw_event" in case:
        return case["raw_event"]
    tool = case.get("tool", "Bash")
    field = "command" if tool == "Bash" else case.get("field", "file_path")
    return json.dumps({"tool_name": tool, "tool_input": {field: command}})


def run(script, event, env=None):
    return subprocess.run(["bash", str(script)], input=event, text=True,
                          stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, env=env).returncode


def check_case(script, name):
    case = cases[name]
    command = case["cmd"]
    expected = case["expect"]
    status = run(script, event_for(case, command))
    if status not in (0, 2):
        raise RuntimeError(f"unexpected hook exit {status} for {name}")
    if status != (0 if expected == "allow" else 2):
        return True
    if expected != "allow" and case.get("tool", "Bash") == "Bash":
        override = case.get("override_cmd", "ALLOW_EVALUATOR_EDIT=1 " + command)
        status = run(script, event_for(case, override))
        if status not in (0, 2):
            raise RuntimeError(f"unexpected hook exit {status} for {name} override")
        return status != (0 if expected == "override" else 2)
    return False


mutations = []
mutations.append(("override-position", replace_once(r"$command !~ /\AALLOW_EVALUATOR_EDIT=1\s/", r"$command !~ /ALLOW_EVALUATOR_EDIT=1\s/"), "review-override-not-leading"))
verbs = "rm|tee|cp|mv|install|truncate|ln|chmod|unlink|rsync"
for verb in ("rm", "tee", "cp", "mv", "install", "truncate"):
    mutations.append(("verb-" + verb, replace_once(verbs, "|".join(v for v in verbs.split("|") if v != verb)), "review-verb-" + verb))
mutations.append(("perl-in-place", replace_once("(?:sed|perl)(?=\\s)", "(?:sed)(?=\\s)"), "review-perl-i"))
for tool in ("NotebookEdit", "MultiEdit"):
    old = "} elsif ($tool =~ /\\A(?:Edit|Write|MultiEdit|NotebookEdit)\\z/) {\n    my $path = $input->{file_path} // $input->{notebook_path};\n    if (normalize($path) =~ $evaluator)"
    new = old.replace("|" + tool, "")
    mutations.append(("tool-" + tool, replace_once(old, new), "review-tool-" + tool))
edit_branch = "} elsif ($tool =~ /\\A(?:Edit|Write|MultiEdit|NotebookEdit)\\z/) {\n    my $path = $input->{file_path} // $input->{notebook_path};\n    if (normalize($path) =~ $evaluator)"
read_branch = "} elsif ($tool eq 'Read') { if (normalize($input->{file_path}) =~ $evaluator) { print 'evaluator'; exit 0; }\n" + edit_branch
mutations.append(("read-evaluator", replace_once(edit_branch, read_branch), "review-read-evaluator"))
mutations.append(("concierge-records", replace_once("concierge-eval/(?!records/)", "concierge-eval/"), "review-concierge-records"))
mutations.append(("local-escape", replace_once(r"\.local/state/reinloom-eval", r".local/state/reinloom-eval"), "review-holdout-lookalike"))
mutations.append(("directory-end", replace_once("(?:/|$|[", "(?:/|["), "review-holdout-root-read"))
evaluator_line = next(line for line in source.splitlines() if line.startswith("my $evaluator = "))
mutations.append(("empty-evaluator", replace_once(evaluator_line, "my $evaluator = qr{};"), "eval-records"))
mutations.append(("orchestration-records", replace_once("orchestration-eval/(?!records/)", "orchestration-eval/"), "eval-records"))
needle = "for my $value (@holdout_values) {"
early = "if ($tool eq 'Bash' && $input->{command} =~ /\\AALLOW_EVALUATOR_EDIT=1\\s/) { print 'allow'; exit 0; }\n" + needle
mutations.append(("holdout-override", replace_once(needle, early), "eval-holdout"))
holdout_check = "if (normalize($value) =~ $holdout) { print 'holdout'; exit 0; }"
mutations.append(("holdout-read", replace_once(holdout_check, "if ($tool ne 'Read' && $value !~ /^cat / && normalize($value) =~ $holdout) { print 'holdout'; exit 0; }"), "eval-holdout"))
mutations.append(("holdout-first-line", replace_once("if (normalize($value) =~ $holdout)", "if (normalize((split /\\n/, $value)[0]) =~ $holdout)"), "review-multiline-holdout"))
mutations.append(("evaluator-first-line", replace_once("my $normalized = normalize($command);", "my $normalized = normalize((split /\\n/, $command)[0]);"), "review-multiline-write"))

mutations.append(("evaluator-suffix-boundary", replace_once(r"orchestration-eval\.mjs(?=$boundary)", r"orchestration-eval\.mjs"), "rereview-bak"))
mutations.append(("evaluator-leading-boundary", replace_once(r"my $evaluator = qr{(?<![\w.\-])scripts/", r"my $evaluator = qr{scripts/"), "rereview-my-scripts"))
mutations.append(("sed-option-boundary", replace_once(r"(?:^|\s)(?:--in-place\b|-[a-zA-Z]*i[a-zA-Z]*\b)", r"(?:--in-place\b|-[a-zA-Z]*i[a-zA-Z]*\b)"), "rereview-sed-n"))
mutations.append(("sed-long-in-place", replace_once(r"--in-place\b|-[a-zA-Z]*i[a-zA-Z]*\b", r"-[a-zA-Z]*i[a-zA-Z]*\b"), "rereview-sed-long"))
mutations.append(("redirect-clobber", replace_once(r">{1,2}[|&]?", r">{1,2}&?"), "rereview-clobber"))
mutations.append(("redirect-amp", replace_once(r">{1,2}[|&]?", r">{1,2}[|]?"), "rereview-amp"))
mutations.append(("redirect-readwrite", replace_once(r"(?:<>|>{1,2}[|&]?)", r"(?:>{1,2}[|&]?)"), "rereview-readwrite"))
mutations.append(("edit-body-scope", replace_once("@holdout_values = map { strings($input->{$_}) } qw(file_path notebook_path);", "@holdout_values = strings($input);"), "rereview-body-Edit"))
mutations.append(("agent-scope", replace_once("@holdout_values = ();", "@holdout_values = strings($input);"), "rereview-agent-prompt"))
mutations.append(("mcp-body-scope", replace_once("@holdout_values = mcp_strings($input);", "@holdout_values = strings($input);"), "rereview-mcp-text"))

with tempfile.TemporaryDirectory() as directory:
    script = Path(directory) / "mutant.sh"
    for name, contents, case in mutations:
        script.write_text(contents)
        if check_case(hook, case):
            raise SystemExit(f"fixture {case} fails on the original hook")
        if run(script, '{"tool_name":"Bash","tool_input":{"command":"echo ok"}}') != 0:
            raise SystemExit(f"mutation {name}: neutral input failed")
        if not check_case(script, case):
            raise SystemExit(f"mutation {name}: fixture {case} did not detect it")
        print(f"mutation {name}: detected by {case}", flush=True)
    invalid = replace_once("echo 'Evaluator guard: invalid event; blocked.' >&2\n        exit 2", "echo 'invalid event' >&2\n        exit 0")
    script.write_text(invalid)
    for name in ("invalid-event", "invalid-command"):
        case = "review-" + name
        if check_case(hook, case) or not check_case(script, case):
            raise SystemExit(f"mutation {name}: fixture did not detect it")
        print(f"mutation {name}: detected by {case}", flush=True)
    parser = replace_once("echo 'Evaluator guard: invalid input or parser failure; blocked.' >&2; exit 2;", "echo 'parser failed' >&2; exit 0;")
    script.write_text(parser)
    fake_perl = Path(directory) / "perl"
    fake_perl.write_text("#!/bin/sh\nexit 127\n")
    fake_perl.chmod(0o755)
    env = dict(os.environ, PATH=directory + os.pathsep + os.environ["PATH"])
    if run(hook, '{"tool_name":"Bash","tool_input":{"command":"echo ok"}}', env) != 2 or run(script, '{"tool_name":"Bash","tool_input":{"command":"echo ok"}}', env) != 0:
        raise SystemExit("mutation parser-failure: boundary did not detect it")
    print("mutation parser-failure: detected by boundary", flush=True)
print(f"evaluator mutations: {len(mutations) + 3}, undetected: 0")
