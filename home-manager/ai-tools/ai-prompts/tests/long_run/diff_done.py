"""Compare done.sh with the exit code Lean proves, for every sequence of up to three line kinds."""
import subprocess,sys,tempfile,pathlib,shutil
from concurrent.futures import ThreadPoolExecutor
L={'malformed':'- [!] S1-{n} | x | run: - | check: true','unselected':'- [ ] S2-{n} | x | run: - | check: true','unchecked':'- [ ] S1-{n} | x | run: - | check: true','pass':'- [x] S1-{n} | x | run: - | check: true','fail':'- [x] S1-{n} | x | run: - | check: false','skipRecorded':'- [-] S1-{n} | x | run: - | check: false','skipUnrecorded':'- [-] S1-{n} | x | run: - | check: false'}
def one(row):
    want,*ks=row.split()
    with tempfile.TemporaryDirectory() as d:
        d=pathlib.Path(d); shutil.copy(sys.argv[1],d/'done.sh')
        (d/'items.md').write_text(''.join(L[k].format(n=i)+'\n' for i,k in enumerate(ks)))
        (d/'pending.md').write_text(''.join(f'## S1-{i}：x\n\n- 理由：許可なし\n- 証拠：e\n\n' for i,k in enumerate(ks) if k=='skipRecorded'))
        got=subprocess.run(['bash',d/'done.sh',d,'S1-'],capture_output=True).returncode
    return (int(want)==got,row,got)
def skip(pending):
    with tempfile.TemporaryDirectory() as d:
        d=pathlib.Path(d); shutil.copy(sys.argv[1],d/'done.sh'); (d/'items.md').write_text(L['skipRecorded'].format(n=10)+'\n'); (d/'pending.md').write_text(pending)
        return subprocess.run(['bash',d/'done.sh',d,'S1-'],capture_output=True).returncode
R,E='- 理由：許可なし\n','- 証拠：e\n'
records=[(3,'## S1-10：x\n\n'+R+E),(1,''),(1,'## S1-10：x\n'),(1,'## S1-10：x\n'+R),(1,'## S1-10：x\n'+E),(1,'## S1-10：x\n- 理由：面倒\n'+E),(1,'## S1-10：x\n'+R+'- 証拠：\n'),(1,'## S1-10：x\n'+R+'- 証拠：\t\n'),(1,'## S1-10：x\n'+R+'- 証拠：<証拠>\n'),(1,'## S1-1：x\n'+R+E),(1,'## S1-100：x\n'+R+E),(1,'## S1-10：x\n'+R+'## S1-11：y\n'+E)]
wrong=[(w,p) for w,p in records if skip(p)!=w]
def raw(items):
    with tempfile.TemporaryDirectory() as d:
        d=pathlib.Path(d); shutil.copy(sys.argv[1],d/'done.sh'); (d/'items.md').write_text(items); (d/'pending.md').write_text('## S1-3：x\n'+R+E)
        return subprocess.run(['bash',d/'done.sh',d,'S1-'],capture_output=True).returncode
ok,left='- [x] S1-1 | x | check: true\n','[ ] S1-2 | x | check: true'
files=[(0,ok),(1,ok+'- '+left),(1,ok.replace('true','cat')+'- '+left+'\n'),(2,ok+'  - '+left+'\n'),(2,ok+'* '+left+'\n'),(2,ok+'1. '+left+'\n'),(2,ok+'-'+left+'\n'),(2,ok+'- [done] S1-2 | x | check: true\n'),(2,ok+'- [x]  | x | check: true\n'),(3,ok+'- [-] S1-3   | x | check: true\n')]
wrong+=[(w,i) for w,i in files if raw(i)!=w]
rows=[r for r in open(sys.argv[2]).read().splitlines() if r]
with ThreadPoolExecutor(6) as ex: res=list(ex.map(one,rows))
bad=[r for r in res if not r[0]]
from collections import Counter
print(f'{len(res)} cases, {len(bad)} mismatches, expected codes {dict(Counter(r[1][0] for r in res))}'); print(bad[:4]); print(f'{len(records)} skip records, {len(files)} item files, {len(wrong)} mismatches', wrong[:2]); sys.exit(bool(bad or wrong))
