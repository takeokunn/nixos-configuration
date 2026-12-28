"""Thirty runs land at once; some die holding or awaiting the turn. No two hold it together, all others finish."""
import subprocess, sys, tempfile, pathlib, time
from concurrent.futures import ThreadPoolExecutor
tool = sys.argv[1]; d = pathlib.Path(tempfile.mkdtemp()); (d / 'objects').mkdir()
def land(cmd, run, *x): return subprocess.run([sys.executable, '-I', tool, cmd, str(d), run, '--lease', '3', '--poll', '0.05', *x], capture_output=True, text=True)
spans = []
def go(i):
    r = land('wait', f'run.{i}', '--timeout', '50')
    if r.returncode: return False
    if i in (3, 11): return True
    t = time.time(); time.sleep(0.05); spans.append((t, time.time())); land('release', f'run.{i}'); return True
with ThreadPoolExecutor(30) as ex: ok = all(ex.map(go, range(30)))
spans.sort(); overlap = sum(a[1] > b[0] for a, b in zip(spans, spans[1:]))
bad = land('wait', '../x').returncode
print(f'{len(spans)} landed, {overlap} overlaps, all served {ok}, bad name exit {bad}'); sys.exit(not (ok and len(spans) == 28 and overlap == 0 and bad == 2))
