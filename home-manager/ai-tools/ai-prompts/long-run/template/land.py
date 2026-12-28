"""Take turns landing on one repository. Usage: land.py wait|release|status <repo.git> [RUN]

wait joins the queue, returns 0 when it is RUN's turn (3 after --timeout seconds, keeping the place),
and renews the lease when RUN already holds the turn. release gives the turn up.
A holder or waiter silent for --lease seconds is dropped, so a dead run blocks nobody. The queue only
saves retries: the push itself must still be refused when main moved."""
import argparse, contextlib, fcntl, os, pathlib, re, sys, time

p = argparse.ArgumentParser(); p.add_argument('command', choices=['wait', 'release', 'status']); p.add_argument('repo')
p.add_argument('run', nargs='?'); p.add_argument('--lease', type=float, default=900); p.add_argument('--timeout', type=float, default=240)
p.add_argument('--poll', type=float, default=2); a = p.parse_args()
if a.command != 'status' and not re.fullmatch(r'[A-Za-z0-9._-]{1,100}', a.run or ''): p.error('RUN must be letters, digits, dot, underscore or hyphen')
if not (pathlib.Path(a.repo) / 'objects').is_dir(): p.error(f'{a.repo} is not a git directory')
queue = pathlib.Path(a.repo) / '.reinloom' / 'land'; queue.mkdir(parents=True, exist_ok=True)

@contextlib.contextmanager
def locked():
    with open(queue.parent / 'land.lock', 'w') as f:
        fcntl.flock(f, fcntl.LOCK_EX); yield

def tickets():
    live = []
    for f in sorted(queue.iterdir()):
        try: age = time.time() - f.stat().st_mtime
        except FileNotFoundError: continue
        if age > a.lease: f.unlink(missing_ok=True)
        else: live.append(f)
    return live
owner = lambda f: f.name.split('_', 1)[1]
mine = lambda: next((f for f in tickets() if owner(f) == a.run), None)

if a.command == 'status':
    with locked():
        for n, f in enumerate(tickets()): print(n, owner(f), f'{time.time() - f.stat().st_mtime:.0f}s')
elif a.command == 'release':
    with locked():
        if f := mine(): f.unlink(missing_ok=True)
else:
    end = time.time() + a.timeout
    while True:
        with locked():
            f = mine()
            if f is None:
                last = max((int(t.name.split('_', 1)[0]) for t in tickets()), default=0)
                f = queue / f'{max(time.time_ns(), last + 1):020d}_{a.run}'; f.touch(exist_ok=False)
            os.utime(f)
            live = tickets()
        if live[0] == f: print(f'TURN: {a.run}'); break
        if time.time() > end: print(f'WAITING: {a.run} at {live.index(f)}'); sys.exit(3)
        time.sleep(a.poll)
