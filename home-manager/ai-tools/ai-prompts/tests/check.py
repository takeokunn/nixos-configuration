import json
import re
import sys
from pathlib import Path

prompts, skills = map(Path, sys.argv[1:3])
owners = set(json.loads(sys.argv[3]))
failures = []
require_count = 0
forbid_count = 0


def check(ok, message):
    if not ok:
        failures.append(message)


def require(text, pattern, label):
    global require_count
    require_count += 1
    check(re.search(pattern, text, re.I | re.S) is not None, label)


def forbid(text, pattern, label):
    global forbid_count
    forbid_count += 1
    check(re.search(pattern, text, re.I | re.S) is None, label)


def frontmatter(path, fields):
    text = path.read_text()
    check(bool(text.strip()), f"empty input: {path}")
    match = re.match(r"\A---\n(.*?)\n---(?:\n|$)", text, re.S)
    if not match:
        failures.append(f"missing frontmatter: {path}")
        return {}
    result = dict(re.findall(r"^([\w-]+):\s*(.+)$", match.group(1), re.M))
    for key in fields:
        check(bool(result.get(key, "").strip(' \"\'')), f"missing {key}: {path}")
    return result


def byte_limit(data, limit):
    return len(data) <= limit


# Exercise the exact byte-limit predicate on both sides of the boundary.
check(byte_limit(b"x" * 9000, 9000), "budget fixture: limit rejected")
check(not byte_limit(b"x" * 9001, 9000), "budget fixture: one byte over accepted")
print("budget fixtures: 2 assertions (9000 and 9001 bytes)")

claude_path = prompts / "CLAUDE.md"
claude_bytes = claude_path.read_bytes()
claude = claude_bytes.decode()
check(bool(claude.strip()), "CLAUDE.md is empty")
lines = len(claude.splitlines())
print(f"CLAUDE.md bytes={len(claude_bytes)} limit=9000 lines={lines} limit<200")
check(byte_limit(claude_bytes, 9000), "CLAUDE.md exceeds 9000 bytes")
check(lines < 200, "CLAUDE.md has 200 or more lines")

commands = {"ask": "[question]", "define": "[message]", "execute": "[task-description]", "qa": "[pr-number-or-url]"}
expected_skills = set("execution-workflow investigation testing code-design trust-boundaries review prompt-engineering technical-writing ai-slop-detector performance-benchmarking pull-request ui-design jujutsu nix-ecosystem common-lisp-ecosystem emacs-lisp-ecosystem".split())
expected_agents = set("explore review verification general-purpose".split())
actual_commands = {p.name for p in (prompts / "commands").iterdir() if p.is_dir()}
actual_skills = {p.name for p in skills.iterdir() if p.is_dir()}
actual_agents = {p.stem for p in (prompts / "agents").glob("*.md")}
for kind, actual, expected in (("commands", actual_commands, set(commands)), ("skills", actual_skills, expected_skills), ("agents", actual_agents, expected_agents)):
    print(f"{kind}: actual={len(actual)} expected={len(expected)}")
    check(actual == expected, f"{kind} mismatch: missing={sorted(expected - actual)} extra={sorted(actual - expected)}")

l1 = 0
for name in sorted(actual_commands):
    path = prompts / "commands" / name / "SKILL.md"
    if not path.is_file():
        failures.append(f"missing {path}")
        continue
    fm = frontmatter(path, ("description", "argument-hint"))
    check(fm.get("argument-hint") == commands.get(name), f"argument-hint mismatch: {path}")
    l1 += len(fm.get("description", "").strip(' \"\'').encode())
for name in sorted(actual_skills):
    path = skills / name / "SKILL.md"
    if not path.is_file():
        failures.append(f"missing {path}")
        continue
    fm = frontmatter(path, ("name", "description"))
    check(fm.get("name", "").strip(' \"\'') == name, f"name mismatch: {path}")
    l1 += len(fm.get("description", "").strip(' \"\'').encode())
for name in sorted(actual_agents):
    path = prompts / "agents" / (name + ".md")
    fm = frontmatter(path, ("name", "description"))
    check(fm.get("name", "").strip(' \"\'') == ("Explore" if name == "explore" else name), f"name mismatch: {path}")
    l1 += len(fm.get("description", "").strip(' \"\'').encode())
for path in sorted(list((prompts / "commands").glob("*/SKILL.md")) + list(skills.glob("*/SKILL.md"))):
    count = len(path.read_text().splitlines())
    print(f"skill lines: {path} {count}")
    check(count < 500, f"SKILL.md has 500 or more lines: {path}")
print(f"L1 description bytes={l1} limit=4000")
check(l1 > 0 and l1 <= 4000, "L1 descriptions empty or exceed 4000 bytes")

# Owner names are expressed as an explicit parenthesized list in the policy.
owner_match = re.search(r"GitHub owners?\s*\(([^)]*)\)", claude, re.I | re.S)
policy_owners = set(re.findall(r"`([a-zA-Z0-9-]+)`", owner_match.group(1))) if owner_match else set()
check(policy_owners == owners and "miseura" in owners, f"CLAUDE owner list mismatch: policy={sorted(policy_owners)} trusted={sorted(owners)}")
other_owner_paragraphs = "\n\n".join(
    paragraph for paragraph in re.split(r"\n\s*\n", claude)
    if re.search(r"\b(?:other|elsewhere|outside)\b", paragraph, re.I)
    and re.search(r"\b(?:repos?(?:itor(?:y|ies))?|owners?)\b", paragraph, re.I)
)
require(other_owner_paragraphs, r"approval|approv|\bask\b", "missing approval rule for other owners")
require(other_owner_paragraphs, r"post|comment|issue", "missing posting rule for other owners")
require(other_owner_paragraphs, r"default.branch", "missing default branch rule for other owners")
require(claude, r"\bdraft\b.{0,100}(?:\bPR\b|pull request)|(?:\bPR\b|pull request).{0,100}\bdraft\b", "missing Draft PR rule")
qa = (prompts / "commands/qa/SKILL.md").read_text()
for pattern, label in [
    (r"(?:critical|important).{0,250}(?:tier|level|stage).{0,30}4", "QA proof tier 4"),
    (r"\bUnproven\b", "QA Unproven"),
    (r"qa-findings\s+counts", "QA finding counts"),
    (r"qa-mermaid-check", "QA Mermaid check"),
    (r"(?:depth|review|full).{0,250}(?:reason|because)", "QA automatic depth and reason"),
    (r"jj interdiff", "QA interdiff"),
    (r"(?:dismiss.{0,400}security|security.{0,400}dismiss)", "QA prohibited dismiss categories"),
]:
    require(qa, pattern, label)

dismiss_paragraphs = "\n\n".join(
    paragraph for paragraph in re.split(r"\n\s*\n", qa)
    if re.search(r"dismiss", paragraph, re.I)
    and re.search(r"\b(?:not|never|must not|do not|cannot|prohibit)\b", paragraph, re.I)
)
for category in ("security", "privacy", "auth", "migration", "schema", "idempotenc", "concurren"):
    require(dismiss_paragraphs, category, f"QA dismiss category: {category}")
testing = (skills / "testing/SKILL.md").read_text()
tests_lens = (skills / "review/references/tests.md").read_text()
define = (prompts / "commands/define/SKILL.md").read_text()
execute = (prompts / "commands/execute/SKILL.md").read_text()
for text, pattern, label in [
    (testing, r"named broken variant.{0,200}observe the property fail on each", "testing: property fails on broken variants"),
    (testing, r"reached zero times is unchecked", "testing: named states need reach counts"),
    (testing, r"preconditions on the model's current state", "testing: exploration chooses actions by preconditions"),
    (testing, r"(?m)^## Property strength$", "testing: Property strength heading"),
    (testing, r"scripted phase sequence.{0,80}are example tests", "testing: scripted exploration is an example test"),
    (tests_lens, r"\"Property strength\".{0,200}calls an example test.{0,200}reach count", "tests lens: property strength flags"),
    (define, r"invariants.{0,200}broken implementation", "define: invariants with broken implementations"),
    (testing, r"own GitHub owners.{0,120}verify behavior with properties", "testing: own repositories default to properties"),
    (testing, r"check the invariants.{0,120}with TLC", "testing: designs are model-checked with TLC"),
    (testing, r"state the contract in Lean 4", "testing: costly pure cores are proved in Lean 4"),
    (testing, r"Add no test library, model, or proof tool", "testing: other owners keep repository conventions"),
    (define, r"\"Choosing the method\" calls for model checking.{0,200}run TLC", "define: model-check the design before specifying"),
    (define, r"proof it needs: a test in the form\s+the\s+testing skill's \"Choosing the method\"", "define: task proof follows the method choice"),
    (execute, r"Verify behavior in the form the testing skill's \"Choosing the method\"", "execute: verify in the selected form"),
    (tests_lens, r"Flag a verification form.{0,120}\"Choosing the method\" does not select", "tests lens: method choice flags"),
]:
    require(text, pattern, label)

all_text = "\n".join(p.read_text() for root in (prompts, skills) for p in root.rglob("*.md") if "tests" not in p.parts)
for pattern in (r"ALLOW_RAW_FILE_OP", r"Ask the user about every design branch", r"or record the gap as an assumption", r"becomes a recorded assumption", r"smallest diff", r"syntax is unverified", r"git patch-id", r"git range-diff"):
    forbid(all_text, pattern, f"forbidden: {pattern}")
print(f"require={require_count} forbid={forbid_count} failures={len(failures)}")
for failure in failures:
    print(f"FAIL: {failure}", file=sys.stderr)
sys.exit(bool(failures))
