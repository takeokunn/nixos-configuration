"""Run control_chart_test.py against mutants of control-chart.py; every mutant must fail the tests.

Usage: control_chart_mutants.py <control-chart.py> <control_chart_test.py>
"""

import os
import subprocess
import sys
import tempfile

MUTANTS = [
    ("SIGMA = 3", "SIGMA = 2"),
    ("BASELINE = 10", "BASELINE = 9"),
    ("D2 = 1.128", "D2 = 1.0"),
    ('out[-1][0]["model"] == r["model"]', 'out[-1][0]["model"] != r["model"]'),
    ("base = segment[:BASELINE]", "base = segment[1:BASELINE]"),
    ("abs(b - a)", "(b - a)"),
    ("limit * (1 - limit) / n", "limit / n"),
    ("if n == 0:", "if n < 0:"),
    ("value < lcl or value > ucl", "value > ucl"),
    ("value < lcl or value > ucl", "value < lcl"),
    ("full = len(seg) >= BASELINE", "full = True"),
    ("if full and position > BASELINE", "if full and position >= BASELINE"),
    ("in_force = (index, own)", "pass"),
    ("return 1 if outside else 0", "return 0"),
]


def tests_pass(script, test):
    env = dict(os.environ, CONTROL_CHART=script)
    return subprocess.run([sys.executable, "-I", test], env=env, capture_output=True).returncode == 0


def main(script, test):
    source = open(script, encoding="utf-8").read()
    if not tests_pass(script, test):
        print("tests fail on the unmodified script", file=sys.stderr)
        return 1
    survived = 0
    with tempfile.TemporaryDirectory() as d:
        for number, (old, new) in enumerate(MUTANTS, 1):
            if source.count(old) != 1:
                print(f"mutant {number}: {old!r} occurs {source.count(old)} times, want 1", file=sys.stderr)
                return 1
            path = os.path.join(d, f"mutant{number}.py")
            with open(path, "w", encoding="utf-8") as f:
                f.write(source.replace(old, new))
            if tests_pass(path, test):
                print(f"mutant {number} survived: {old!r} -> {new!r}", file=sys.stderr)
                survived += 1
    if survived:
        return 1
    print(f"control-chart: {len(MUTANTS)} mutants killed")
    return 0


if __name__ == "__main__":
    sys.exit(main(*sys.argv[1:3]))
