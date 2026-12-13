"""Tests for long-run/template/control-chart.py. CONTROL_CHART names the script under test."""

import os
import subprocess
import sys
import tempfile
import unittest

SCRIPT = os.environ["CONTROL_CHART"]


def rec(n, model="m1", s=(9, 10), p=(9, 10), cost=1.0, prompts="a", base="b"):
    return (
        f"round {n} | 2026-12-13T10:{n % 60:02d}:00+09:00 | model={model} | prompts={prompts} | base={base}"
        f" | item=I-01 | scenarios={s[0]}/{s[1]} | predictions={p[0]}/{p[1]} | cost_usd={cost}"
        " | redo=0 | holdout_queries=0"
    )


def alternating(start, count, model="m1", low=1.0, high=2.0, **kw):
    return [rec(start + i, model, cost=low if i % 2 == 0 else high, **kw) for i in range(count)]


def run(*files):
    """Write each list of lines to a file, run the script, return (exit status, stdout, stderr)."""
    with tempfile.TemporaryDirectory() as d:
        paths = []
        for i, lines in enumerate(files):
            path = os.path.join(d, f"log-{i}.md")
            with open(path, "w", encoding="utf-8") as f:
                f.write("\n".join(lines) + "\n")
            paths.append(path)
        done = subprocess.run([sys.executable, "-I", SCRIPT, *paths], capture_output=True, text=True)
    return done.returncode, done.stdout, done.stderr


def out_lines(stdout):
    return [line for line in stdout.splitlines() if line.startswith("out ")]


class Limits(unittest.TestCase):
    def test_limits_of_a_stable_segment(self):
        code, out, _ = run(alternating(1, 12))
        self.assertEqual(code, 0)
        self.assertIn("segment 1 model=m1 rounds=1-12 count=12 status=limits", out)
        self.assertIn("scenarios pbar=0.900000", out)
        self.assertIn("predictions pbar=0.900000", out)
        # mean 1.5, mean moving range 1, sigma 1 / 1.128, limits 1.5 -+ 3 sigma
        self.assertIn("cost_usd center=1.500000 lcl=-1.159574 ucl=4.159574", out)
        self.assertIn("outside=0", out)

    def test_limits_use_only_the_first_ten_rounds(self):
        code, out, _ = run(alternating(1, 10) + [rec(11, cost=3.0), rec(12, cost=3.0)])
        self.assertEqual(code, 0)
        self.assertIn("center=1.500000", out)

    def test_cost_above_the_upper_limit(self):
        code, out, _ = run(alternating(1, 10) + [rec(11, cost=4.1), rec(12, cost=4.2)])
        self.assertEqual(code, 1)
        self.assertEqual(
            out_lines(out),
            ["out round=12 metric=cost_usd value=4.200000 lcl=-1.159574 ucl=4.159574 limits_from=segment-1"],
        )

    def test_cost_below_the_lower_limit(self):
        base = alternating(1, 10, low=10.0, high=10.2)
        code, out, _ = run(base + [rec(11, cost=9.6), rec(12, cost=9.5)])
        self.assertEqual(code, 1)
        self.assertEqual([line.split()[1] for line in out_lines(out)], ["round=12"])

    def test_pass_rate_below_the_p_chart_limit(self):
        # pbar 0.9, n 10: limits 0.9 -+ 3 sqrt(0.9 * 0.1 / 10) = 0.615..1
        code, out, _ = run(alternating(1, 10) + [rec(11, s=(7, 10)), rec(12, s=(6, 10))])
        self.assertEqual(code, 1)
        self.assertEqual(len(out_lines(out)), 1)
        self.assertIn("round=12 metric=scenarios value=0.600000 lcl=0.615", out_lines(out)[0])

    def test_prediction_rate_above_the_p_chart_limit(self):
        base = alternating(1, 10, p=(5, 10))
        code, out, _ = run(base + [rec(11, p=(5, 10)), rec(12, p=(10, 10))])
        self.assertEqual(code, 1)
        self.assertEqual([line.split()[1:3] for line in out_lines(out)], [["round=12", "metric=predictions"]])

    def test_p_limits_follow_the_trial_count_of_each_point(self):
        # 0.79 is inside the n=10 limits (0.615..1) but outside the tighter n=100 limits (0.81..0.99).
        code, out, _ = run(alternating(1, 10) + [rec(11, s=(79, 100))])
        self.assertEqual(code, 1)
        self.assertIn("metric=scenarios value=0.790000", out)

    def test_a_point_with_no_trials_after_the_baseline_is_skipped(self):
        code, out, _ = run(alternating(1, 10) + [rec(11, s=(0, 0))])
        self.assertEqual(code, 0)
        self.assertIn("outside=0", out)

    def test_points_with_no_trials_are_skipped(self):
        code, out, _ = run(alternating(1, 10, s=(0, 0)) + [rec(11, s=(0, 0))])
        self.assertEqual(code, 0)
        self.assertNotIn("scenarios", out)
        self.assertIn("predictions pbar=0.900000", out)


class Segments(unittest.TestCase):
    def test_only_a_model_change_starts_a_segment(self):
        lines = alternating(1, 6, prompts="a", base="b") + alternating(7, 6, prompts="c", base="d")
        code, out, _ = run(lines)
        self.assertEqual(code, 0)
        self.assertEqual(out.count("segment "), 1)

    def test_a_new_segment_is_watched_with_the_previous_limits(self):
        # Segment 2 costs about 10, far above segment 1's limits: its first rounds are out.
        lines = alternating(1, 10) + alternating(11, 3, "m2", low=10.0, high=10.2)
        code, out, _ = run(lines)
        self.assertEqual(code, 1)
        self.assertIn("segment 2 model=m2 rounds=11-13 count=3 status=baseline-incomplete", out)
        self.assertEqual([line.split()[1] for line in out_lines(out)], ["round=11", "round=12", "round=13"])
        self.assertTrue(all(line.endswith("limits_from=segment-1") for line in out_lines(out)))

    def test_a_full_segment_uses_its_own_limits_after_the_baseline(self):
        lines = alternating(1, 10) + alternating(11, 12, "m2", low=10.0, high=10.2)
        code, out, _ = run(lines)
        # Rounds 11-20 are baseline rounds of segment 2 and are still judged by segment 1's limits.
        self.assertEqual(code, 1)
        self.assertEqual(len(out_lines(out)), 10)
        self.assertIn("segment 2 model=m2 rounds=11-22 count=12 status=limits", out)
        self.assertIn("cost_usd center=10.100000", out)
        self.assertNotIn("round=21", out)
        self.assertNotIn("round=22", out)

    def test_a_segment_shorter_than_the_baseline_is_not_judged(self):
        lines = alternating(1, 10) + [rec(11, "m2", cost=50.0), rec(12, "m2", cost=60.0)] + alternating(13, 10, "m3")
        code, out, _ = run(lines)
        self.assertEqual(code, 0)
        self.assertIn("segment 2 model=m2 rounds=11-12 count=2 status=not-judged", out)
        self.assertEqual(out_lines(out), [])

    def test_the_limits_in_force_skip_a_short_segment(self):
        lines = alternating(1, 10) + [rec(11, "m2", cost=1.5)] + [rec(12 + i, "m3", cost=9.0) for i in range(2)]
        code, out, _ = run(lines)
        self.assertEqual(code, 1)
        self.assertEqual([line.split()[1] for line in out_lines(out)], ["round=12", "round=13"])
        self.assertTrue(all("limits_from=segment-1" in line for line in out_lines(out)))

    def test_a_short_first_segment_has_no_limits(self):
        code, out, _ = run([rec(1, cost=99.0), rec(2, cost=1.0)])
        self.assertEqual(code, 0)
        self.assertIn("segment 1 model=m1 rounds=1-2 count=2 status=baseline-incomplete", out)
        self.assertEqual(out_lines(out), [])

    def test_a_segment_continues_across_files(self):
        code, out, _ = run(alternating(1, 6), alternating(7, 6))
        self.assertEqual(code, 0)
        self.assertIn("segment 1 model=m1 rounds=1-12 count=12 status=limits", out)


class Input(unittest.TestCase):
    def test_lines_that_are_not_records_are_ignored(self):
        header = [
            "# log",
            "round <n> | <ISO 8601> | model=<id> | prompts=<rev>",
            "round numbers are 1-based",
        ]
        code, out, _ = run(header + alternating(1, 10))
        self.assertEqual(code, 0)
        self.assertIn("count=10", out)

    def test_malformed_record_is_rejected_with_its_line(self):
        for bad in (
            "round 11 | garbage",
            rec(11).replace("scenarios=9/10", "scenarios=9-10"),
            rec(11).replace("cost_usd=1.0", "cost_usd=-1"),
            rec(11, s=(11, 10)),
        ):
            code, out, err = run(alternating(1, 10) + [bad])
            self.assertEqual(code, 2, bad)
            self.assertIn("log-0.md:11:", err)
            self.assertEqual(out, "")

    def test_round_numbers_must_increase(self):
        code, _, err = run([rec(2), rec(1)])
        self.assertEqual(code, 2)
        self.assertIn("round 1 does not follow round 2", err)

    def test_no_records_and_no_arguments_and_missing_file(self):
        self.assertEqual(run(["# only a header"])[0], 2)
        self.assertEqual(subprocess.run([sys.executable, "-I", SCRIPT], capture_output=True).returncode, 2)
        self.assertEqual(
            subprocess.run([sys.executable, "-I", SCRIPT, "/nonexistent/log.md"], capture_output=True).returncode, 2
        )


if __name__ == "__main__":
    unittest.main()
