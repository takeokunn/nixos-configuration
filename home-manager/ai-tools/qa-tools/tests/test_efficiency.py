import datetime
import itertools
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

root = Path(sys.argv[1])
names = ["month","dream","codex","local","host","outcome","elapsed","daily"]
assert __debug__


def check(name, value, invalid=False):
    raw = value if isinstance(value,str) else json.dumps(value)
    p = subprocess.run([sys.executable, "-I", root/("ai-"+name)], input=raw, text=True, capture_output=True, timeout=10)
    if invalid:
        assert p.returncode == 2 and not p.stdout and p.stderr.strip()=="invalid or incomplete measurement", p
    else:
        assert p.returncode == 0, p
        return json.loads(p.stdout)


def month():
    start = datetime.date(2026,12,15)
    rows = [dict(date=str(start+datetime.timedelta(days=i)),inputTokens=i,cacheCreationTokens=1,cacheReadTokens=2,outputTokens=3,totalTokens=i+6) for i in range(31)]
    x = dict(start=str(start),reset=[rows[0]["date"]],codex={"daily":rows},claude={"daily":rows[::-1]})
    y = check("month", x)
    assert y["claude"] == y["codex"]
    assert y["codex"]["reset"]["daily"]==6 and y["codex"]["all"]["daily"]==21 and y["codex"]["other"]["days"]==30
    for r in (rows[:-1], rows[:-1]+[rows[0]], rows[1:]+[dict(rows[0],totalTokens=10)]):
        check("month",dict(x,claude={"daily":r}),True)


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
            p=subprocess.run([sys.executable,"-I",root/"ai-codex",mode],env={"PATH":d},capture_output=True,text=True,timeout=5)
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


def elapsed():
    for k in range(1,6):
        x=dict(accepted=0,verified=10,intervals=[["setup",0,5],["build",k,8],["setup",0,3]])
        y=check("elapsed",x)
        z=y["exclusive"]
        assert sum(z.values())==y["elapsed"]==10 and z["setup"]==k and z["build"]==3 and z["overlap"]==5-k and z["unknown"]==2
        assert check("elapsed",dict(x,intervals=x["intervals"][::-1]))==y
    check("elapsed",dict(x,verified=6),True)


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


for i in ([int(sys.argv[2])] if len(sys.argv)>2 else range(8)):
    name=names[i]
    if name not in ("codex","daily"):
        check(name,"{}",True)
    globals()[name]()
    print("ok",name)
