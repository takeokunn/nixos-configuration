import datetime
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


class InstalledEfficiencyTests(unittest.TestCase):
    def invoke(self, name, payload):
        return subprocess.run(
            [self.bin_dir / f"ai-{name}"], input=payload, capture_output=True, timeout=10
        )

    def measurement(self, name, value):
        result = self.invoke(name, encode(value))
        self.assertEqual(result.returncode, 0, result)
        return json.loads(result.stdout)

    def rejects(self, name, payload):
        result = self.invoke(name, payload)
        self.assertEqual(
            (result.returncode, result.stdout, result.stderr),
            (2, b"", b"invalid or incomplete measurement\n"),
        )

    def invalid_json(self, name, valid, **invalid_fields):
        self.measurement(name, valid)
        tail = encode(valid)[1:]
        malformed = {
            "duplicate root key": b'{"probe": 0, "probe": 1, ' + tail,
            "duplicate nested key": b'{"probe": {"value": 0, "value": 1}, ' + tail,
            "NaN": b'{"probe": NaN, ' + tail,
            "Infinity": b'{"probe": Infinity, ' + tail,
            "-Infinity": b'{"probe": -Infinity, ' + tail,
            "invalid UTF-8": b'{"probe": "\xff", ' + tail,
        }
        malformed.update(
            (f"invalid {key}", encode(valid | {key: value}))
            for key, value in invalid_fields.items()
        )
        for case, payload in malformed.items():
            with self.subTest(case=case):
                self.rejects(name, payload)

    def test_month_json(self):
        start = datetime.date(2026, 12, 15)
        rows = [
            dict(date=str(start + datetime.timedelta(days=i)), inputTokens=i,
                 cacheCreationTokens=1, cacheReadTokens=2, outputTokens=3, totalTokens=i + 6)
            for i in range(31)
        ]
        record = dict(start=str(start), codex={"daily": rows}, claude={"daily": rows})
        self.assertEqual(self.measurement("month", record)["comparison"]["status"], "skipped")
        self.invalid_json("month", record | {"reset": [str(start)]}, reset="unknown")

    def test_dream_launch(self):
        log = (
            b"[cycle.synthesize] start\n"
            b"[dream] synthesize: 0 + 5 synthesis-budget deferred + 0 triage-deferred\n"
            b"Dream cycle (ok) in 101.3s:\n  totals: synth_transcripts=8\n"
        )
        result = self.invoke("dream", log)
        self.assertEqual(result.returncode, 0, result)
        self.assertEqual(json.loads(result.stdout)["action"], "audit")

    def test_codex_launch(self):
        with tempfile.TemporaryDirectory() as directory:
            fake = Path(directory) / "codex"
            fake.write_text(f"#!{sys.executable}\nimport json, sys\nprint(json.dumps(sys.argv[1:]))\n")
            fake.chmod(0o700)
            result = subprocess.run(
                [self.bin_dir / "ai-codex", "lean"],
                env={"PATH": directory}, capture_output=True, timeout=10,
            )
        self.assertEqual(result.returncode, 0, result)
        self.assertEqual(json.loads(result.stdout), [
            "-c", "mcp_servers.playwright.enabled=false",
            "-c", "mcp_servers.chrome-devtools.enabled=false",
        ])

    def test_local_json(self):
        labels = ["11"] * 20 + ["00"] * 80
        self.rejects("local", encode({"labels": labels}))
        self.invalid_json(
            "local", dict(labels=labels, freeBytes=48 * 2**30), freeBytes=True, labels=None
        )

    def test_host_json(self):
        flags = ("registered", "connected", "sameRevision", "portable", "allowed")
        self.assertEqual(self.measurement("host", {"diskBytes": 0}), "storage")
        self.assertEqual(
            self.measurement("host", dict.fromkeys(flags, False) | {"diskBytes": 256 * 2**30}),
            "local",
        )
        self.invalid_json("host", {"diskBytes": 0}, registered=1, needBytes=0, availableBytes=None)

    def test_outcome_json(self):
        stream = dict(
            streamId="0", completionBasis="verified", tokenUsage=dict(kind="known", value=10),
            reworkCount=dict(kind="known", value=0),
        )
        group = dict(streams=[stream], seconds=100, days=7, elapsedMs=[100], latencyMs=[100])
        self.rejects("outcome", encode(dict(base=group, trial=group)))
        self.invalid_json(
            "outcome",
            dict(base=group, trial=group, matched=True),
            matched=1,
            trial=group | {"streams": [stream | {"tokenUsage": dict(kind="known", value=None)}]},
        )

    def test_elapsed_json(self):
        unfinished = dict(accepted=0, verified=None, observed=10, intervals=[])
        self.assertEqual(
            self.measurement("elapsed", unfinished), {"unfinished": {"count": 1, "ageMs": 10}}
        )
        self.invalid_json("elapsed", unfinished, observed=None, intervals=None)

    def test_daily_json(self):
        self.assertEqual(self.measurement("daily", {}), {"decision": "unknown"})
        self.invalid_json("daily", {"evidenceComplete": False}, evidenceComplete=0, quality="true")


def encode(value):
    return json.dumps(value, allow_nan=False).encode("utf-8")


if __name__ == "__main__":
    InstalledEfficiencyTests.bin_dir = Path(sys.argv.pop(1)).resolve()
    unittest.main(verbosity=2)
