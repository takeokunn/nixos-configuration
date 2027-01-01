import datetime
import itertools
import json
from pathlib import Path
import subprocess
import sys
import tempfile

root = Path(sys.argv[1])
names = ["month","dream","codex","local","host","outcome","elapsed","daily"]
assert __debug__


def check(name, value, invalid=False):
    if not isinstance(value, (bytes, str)):
        value = json.dumps(value, allow_nan=False)
    raw = value.encode("utf-8") if isinstance(value, str) else value
    p = run(name, raw)
    if invalid:
        assert p.returncode == 2 and not p.stdout and p.stderr == b"invalid or incomplete measurement\n", p
    else:
        assert p.returncode == 0, p
        return json.loads(p.stdout)


def run(name, raw):
    return subprocess.run(
        [root / f"ai-{name}"], input=raw, capture_output=True, timeout=10
    )


def invalid_json(name, valid, **invalid_fields):
    raw = json.dumps(valid, allow_nan=False).encode("utf-8")
    cases = {
        "duplicate root key": b'{"probe": 0, "probe": 1, ' + raw[1:],
        "duplicate nested key": b'{"probe": {"value": 0, "value": 1}, ' + raw[1:],
        "NaN": b'{"probe": NaN, ' + raw[1:],
        "Infinity": b'{"probe": Infinity, ' + raw[1:],
        "-Infinity": b'{"probe": -Infinity, ' + raw[1:],
        "invalid UTF-8": b'{"probe": "\xff", ' + raw[1:],
    }
    cases.update(
        (f"invalid {key}", json.dumps(dict(valid, **{key: value})).encode("utf-8"))
        for key, value in invalid_fields.items()
    )
    failures = []
    for case, payload in cases.items():
        p = run(name, payload)
        expected = (2, b"", b"invalid or incomplete measurement\n")
        actual = (p.returncode, p.stdout, p.stderr)
        if actual != expected:
            failures.append(
                f"{case}: exit={p.returncode}, stdout={bool(p.stdout)}, stderr={p.stderr!r}"
            )
    assert not failures, f"ai-{name}: " + ", ".join(failures)
    print(f"ai-{name}: rejected {len(cases)} malformed inputs")


def month():
    start = datetime.date(2026,12,15)
    rows = [dict(date=str(start+datetime.timedelta(days=i)),inputTokens=i,cacheCreationTokens=1,cacheReadTokens=2,outputTokens=3,totalTokens=i+6) for i in range(31)]
    x = dict(start=str(start),reset=[rows[0]["date"]],codex={"daily":rows},claude={"daily":rows[::-1]})
    y = check("month", x)
    assert y["claude"] == y["codex"]
    assert y["codex"]["reset"]["daily"]==6 and y["codex"]["all"]["daily"]==21 and y["codex"]["other"]["days"]==30
    for r in (rows[:-1], rows[:-1]+[rows[0]], rows[1:]+[dict(rows[0],totalTokens=10)]):
        check("month",dict(x,claude={"daily":r}),True)
    without_reset = dict(x)
    del without_reset["reset"]
    assert check("month", without_reset)["comparison"]["status"] == "skipped"
    invalid_json("month", x, reset="unknown")


def dream():
    for b,t in itertools.product((0,5),repeat=2):
        log=f"[cycle.synthesize] start\n[dream] synthesize: 0 + {b} synthesis-budget deferred + {t} triage-deferred\nDream cycle (ok) in 101.3s:\n  totals: synth_transcripts=8\n"
        y=check("dream",log)
        assert (y["budget"],y["triage"],y["seconds"])==(b,t,101.3)
        assert y["action"]==("time" if t else "audit" if b else "keep")
    for tail in ("[cycle.synthesize] start", "nightly dream run failed","Dream cycle (failed)"):
        check("dream",log+tail,True)
    check("dream",log.replace("Dream cycle","[cycle.synthesize] start\nDream cycle"),True)


def codex():
    with tempfile.TemporaryDirectory() as d:
        fake=Path(d)/"codex"
        fake.write_text("#!"+sys.executable+"\nimport sys,json\nprint(json.dumps(sys.argv[1:]))\n")
        fake.chmod(0o700)
        for mode in ("normal","lean","120000","200000","300000","0"):
            p=subprocess.run([root/"ai-codex",mode],env={"PATH":d},capture_output=True,text=True,timeout=5)
            if mode=="0":
                assert p.returncode==2 and not p.stdout
                continue
            assert p.returncode==0
            expect=[] if mode=="normal" else ["-c","mcp_servers.playwright.enabled=false","-c","mcp_servers.chrome-devtools.enabled=false"] if mode=="lean" else ["-c","model_auto_compact_token_limit="+mode]
            assert json.loads(p.stdout)==expect


def local():
    for missing,fp,mem in itertools.product((0,1),(4,5),(47,48)):
        rows=["10"]*missing+["11"]*(20-missing)+["01"]*fp+["00"]*(80-fp)
        y=check("local",dict(labels=rows,freeBytes=mem*2**30))
        assert y["candidate"]==(missing==0 and fp==4 and mem==48)
    labels = ["11"] * 20 + ["00"] * 80
    check("local", dict(labels=labels), True)
    invalid_json("local", dict(labels=labels, freeBytes=48 * 2**30),
                 freeBytes=True, labels=None)


def host():
    names=["registered","connected","sameRevision","portable","allowed"]
    x=dict.fromkeys(names,True)
    x.update(diskBytes=256*2**30,needBytes=1,availableBytes=1)
    assert check("host",x)=="candidate"
    for k in names:
        assert check("host",dict(x,**{k:False}))=="local"
        check("host",dict(x,**{k:1}),True)
    assert check("host",dict(x,availableBytes=0))=="local"
    assert check("host",dict(x,diskBytes=x["diskBytes"]-1))=="storage"
    assert check("host", {"diskBytes": 0}) == "storage"
    assert check("host", dict.fromkeys(names, False) | {"diskBytes": x["diskBytes"]}) == "local"
    invalid_json("host", {"diskBytes": 0}, registered=1, needBytes=0, availableBytes=None)


def outcome():
    def known(n):
        return dict(kind="known",value=n)
    rows=[dict(streamId=str(i),completionBasis="verified",tokenUsage=known(10),reworkCount=known(0)) for i in range(30)]
    a=dict(streams=rows,seconds=110,days=7,elapsedMs=[100]*30,latencyMs=[100]*30)
    b=dict(a,seconds=100)
    def decision(expected,matched=True,**delta):
        v=check("outcome",dict(base=a,trial=dict(b,**delta),matched=matched))
        assert v["decision"]==expected, v
    for ms, tail, expected in [(90,100,"candidate"),(91,100,"reject"),(89,101,"reject")]:
        v=check("outcome",dict(matched=True,base=a,trial=dict(b,elapsedMs=[ms]*28+[tail]*2)))
        assert v["speed"]==expected
    decision("candidate")
    decision("reject",seconds=101)
    decision("unknown",False)
    decision("unknown",days=6)
    decision("reject",latencyMs=[106]*30)
    decision("reject",streams=rows[:-1]+[dict(rows[-1],reworkCount=known(1))])
    decision("unknown",streams=rows[:-1]+[dict(rows[-1],tokenUsage={"kind":"unknown"})])
    decision("reject",elapsedMs=[90]*29,streams=rows[:-1]+[dict(rows[-1],completionBasis="report_only")])
    decision("candidate",seconds=110,streams=[dict(r,tokenUsage=known(9)) for r in rows])
    check("outcome", dict(base=a, trial=b), True)
    invalid_json("outcome", dict(base=a, trial=b, matched=True), matched=1,
                 trial=dict(b, streams=[dict(rows[0], tokenUsage=known(None)), *rows[1:]]))


def elapsed():
    for k in range(1,6):
        x=dict(accepted=0,verified=10,intervals=[["setup",0,5],["build",k,8],["setup",0,3]])
        y=check("elapsed",x)
        z=y["exclusive"]
        assert sum(z.values())==y["elapsed"]==10 and z["setup"]==k and z["build"]==3 and z["overlap"]==5-k and z["unknown"]==2
        assert check("elapsed",dict(x,intervals=x["intervals"][::-1]))==y
    check("elapsed",dict(x,verified=6),True)
    unfinished = dict(accepted=0, verified=None, observed=10, intervals=[])
    assert check("elapsed", unfinished) == {"unfinished": {"count": 1, "ageMs": 10}}
    invalid_json("elapsed", unfinished, observed=None, intervals=None)


def daily():
    def day(i, prefix, n):
        ids=[prefix+str(i)+"-"+str(j) for j in range(8)]
        return dict(weekday=i,requests=dict.fromkeys(ids,"small"),accepted=ids[:n]*2,reset=False,intervention=[[0,100],[80,130]])
    x=dict(base=[day(i,"a",5) for i in range(7)], trial=[day(i,"b",6) for i in range(7)],
           quality=True,budget=True,tail=True,rework=True,matched=True,evidenceComplete=True,followedSevenDays=True)
    assert check("daily",{"evidenceComplete":False})["decision"]=="unknown"
    x["base"][1]["accepted"].append(x["base"][0]["accepted"].pop())
    check("daily",x,True)
    x["base"][0]["accepted"].pop(4)
    y=check("daily",x)
    assert y==dict(decision="candidate",baseDaily=5,trialDaily=6,baseMs=910,trialMs=910)
    for k in ("quality","budget","tail","rework","evidenceComplete","matched","followedSevenDays"):
        assert check("daily",dict(x,**{k:False}))["decision"]!="candidate"
    for n in (3,4):
        x["trial"]=[day(i,"b",5+int(i<n)) for i in range(7)]
        assert check("daily",x)["decision"]==("candidate" if n==4 else "reject")
    x["trial"][0]["intervention"]=[[0,131]]
    assert check("daily",x)["decision"]=="reject"
    x["trial"][0]["intervention"]=None
    check("daily",x,True)
    assert check("daily", {}) == {"decision": "unknown"}
    invalid_json("daily", {"evidenceComplete": False}, evidenceComplete=0, quality="true")


failures = []
for i in ([int(sys.argv[2])] if len(sys.argv)>2 else range(len(names))):
    name=names[i]
    if name not in ("codex","daily"):
        check(name,"{}",True)
    try:
        globals()[name]()
    except AssertionError as exc:
        failures.append(name)
        print(f"FAIL {name}: {exc}", file=sys.stderr)
    else:
        print("ok", name)
if failures:
    sys.exit(1)
