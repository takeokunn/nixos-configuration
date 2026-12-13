#!/usr/bin/env python3
"""Compute Shewhart control limits from round records and list the points outside them.

Usage: control-chart.py <log-YYYY-MM.md>...

Reads the `round ...` lines of the given files in order (format: the header of log-YYYY-MM.md).
Exit 0: no point outside the limits. Exit 1: at least one point outside. Exit 2: unreadable input.
"""

import math
import re
import sys

SIGMA = 3
BASELINE = 10
D2 = 1.128  # E[range of 2 samples] / sigma, for the moving-range estimate of sigma

RECORD = re.compile(
    r"^round (?P<n>\d+) \| (?P<time>\S+) \| model=(?P<model>\S+) \| prompts=(?P<prompts>\S+)"
    r" \| base=(?P<base>\S+) \| item=(?P<item>\S+)"
    r" \| scenarios=(?P<s_ok>\d+)/(?P<s_all>\d+) \| predictions=(?P<p_ok>\d+)/(?P<p_all>\d+)"
    r" \| cost_usd=(?P<cost>\d+(?:\.\d+)?) \| redo=(?P<redo>\d+) \| holdout_queries=(?P<holdout>\d+)$"
)

# metric -> (successes, trials) for p charts; the individuals chart reads one value.
P_METRICS = {"scenarios": ("s_ok", "s_all"), "predictions": ("p_ok", "p_all")}


class InputError(Exception):
    pass


def parse(paths):
    rounds = []
    for path in paths:
        try:
            with open(path, encoding="utf-8") as f:
                lines = f.read().splitlines()
        except OSError as e:
            raise InputError(f"{path}: {e.strerror}")
        for number, line in enumerate(lines, 1):
            if not re.match(r"round \d", line):
                continue
            m = RECORD.match(line)
            if not m:
                raise InputError(f"{path}:{number}: malformed round record")
            r = m.groupdict()
            for ok, all_ in (("s_ok", "s_all"), ("p_ok", "p_all")):
                if int(r[ok]) > int(r[all_]):
                    raise InputError(f"{path}:{number}: {ok} exceeds {all_}")
            r["n"] = int(r["n"])
            if rounds and r["n"] <= rounds[-1]["n"]:
                raise InputError(f"{path}:{number}: round {r['n']} does not follow round {rounds[-1]['n']}")
            rounds.append(r)
    return rounds


def segments(rounds):
    """Split where the model changes; nothing else starts a segment."""
    out = []
    for r in rounds:
        if out and out[-1][0]["model"] == r["model"]:
            out[-1].append(r)
        else:
            out.append([r])
    return out


def p_limits(base, ok, all_):
    trials = sum(int(r[all_]) for r in base)
    if trials == 0:
        return None
    return sum(int(r[ok]) for r in base) / trials


def i_limits(values):
    mean = sum(values) / len(values)
    moving = [abs(b - a) for a, b in zip(values, values[1:])]
    sigma = sum(moving) / len(moving) / D2
    return mean, mean - SIGMA * sigma, mean + SIGMA * sigma


def limits_of(segment):
    base = segment[:BASELINE]
    limits = {}
    for metric, (ok, all_) in P_METRICS.items():
        pbar = p_limits(base, ok, all_)
        if pbar is not None:
            limits[metric] = pbar
    limits["cost_usd"] = i_limits([float(r["cost"]) for r in base])
    return limits


def judge(r, metric, limit):
    """Return (value, lcl, ucl) when the point is outside, else None."""
    if metric == "cost_usd":
        value = float(r["cost"])
        _, lcl, ucl = limit
    else:
        ok, all_ = P_METRICS[metric]
        n = int(r[all_])
        if n == 0:
            return None
        value = int(r[ok]) / n
        half = SIGMA * math.sqrt(limit * (1 - limit) / n)
        lcl, ucl = max(0.0, limit - half), min(1.0, limit + half)
    if value < lcl or value > ucl:
        return value, lcl, ucl
    return None


def main(argv):
    if not argv:
        print(__doc__.strip().splitlines()[2], file=sys.stderr)
        return 2
    try:
        rounds = parse(argv)
    except InputError as e:
        print(f"control-chart.py: {e}", file=sys.stderr)
        return 2
    if not rounds:
        print("control-chart.py: no round records", file=sys.stderr)
        return 2

    segs = segments(rounds)
    outside = 0
    in_force = None  # (segment index, limits) of the latest segment with a full baseline
    for index, seg in enumerate(segs, 1):
        first, last = seg[0]["n"], seg[-1]["n"]
        full = len(seg) >= BASELINE
        is_last = index == len(segs)
        head = f"segment {index} model={seg[0]['model']} rounds={first}-{last} count={len(seg)}"
        if full:
            own = limits_of(seg)
            print(f"{head} status=limits")
            for metric, limit in own.items():
                if metric == "cost_usd":
                    print(f"  {metric} center={limit[0]:.6f} lcl={limit[1]:.6f} ucl={limit[2]:.6f}")
                else:
                    print(f"  {metric} pbar={limit:.6f}")
        elif is_last:
            print(f"{head} status=baseline-incomplete")
        else:
            print(f"{head} status=not-judged")
            continue

        for position, r in enumerate(seg, 1):
            if full and position > BASELINE:
                source, limits = index, own
            elif in_force is not None:
                source, limits = in_force
            else:
                continue
            for metric, limit in limits.items():
                hit = judge(r, metric, limit)
                if hit:
                    outside += 1
                    value, lcl, ucl = hit
                    print(
                        f"out round={r['n']} metric={metric} value={value:.6f}"
                        f" lcl={lcl:.6f} ucl={ucl:.6f} limits_from=segment-{source}"
                    )
        if full:
            in_force = (index, own)

    print(f"outside={outside}")
    return 1 if outside else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
