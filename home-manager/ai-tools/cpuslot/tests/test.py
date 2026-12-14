import ast
import math
import os
import random
import re
import subprocess
import sys
import tempfile
import time
from pathlib import Path

CPUSLOT = os.environ['CPUSLOT']
POOL = 4
PY = sys.executable
root = Path(tempfile.mkdtemp())
checks = 0
dirs = 0

# Build environments on macOS have no vm_stat on PATH; this one reports about 15 GB free.
bin_dir = root / 'bin'
bin_dir.mkdir()
(bin_dir / 'vm_stat').write_text(f'''#!{PY}
print("""Mach Virtual Memory Statistics: (page size of 16384 bytes)
Pages free:                              1000000.
Pages active:                             100000.
Pages inactive:                            10000.
Pages speculative:                          1000.
Pages purgeable:                             100.""")
''')
(bin_dir / 'vm_stat').chmod(0o755)

JOB = root / 'job.py'
JOB.write_text('''import os, sys, time
log, secs, tag = sys.argv[1], float(sys.argv[2]), sys.argv[3]
if len(sys.argv) > 4:
    open(sys.argv[4], 'w').close()
start = time.time()
time.sleep(secs)
with open(log, 'a') as f:
    f.write('%s %f %f %s\\n' % (tag, start, time.time(), os.environ['CPUSLOT_N']))
''')


def check(condition, message):
    global checks
    checks += 1
    if not condition:
        sys.exit('FAIL: ' + message)


def wait_until(predicate, message, timeout):
    deadline = time.time() + timeout
    while not predicate():
        if time.time() > deadline:
            sys.exit('FAIL: ' + message)
        time.sleep(0.05)
    check(True, message)


def fresh_dir():
    global dirs
    dirs += 1
    return str(root / ('pool-%d' % dirs))


def env(slot_dir, **extra):
    result = dict(os.environ)
    for name in ('CPUSLOT_N', 'MAKEFLAGS', 'NIX_CONFIG'):
        result.pop(name, None)
    result.update(CPUSLOT_DIR=slot_dir, CPUSLOT_POOL=str(POOL), CPUSLOT_MEM_PER_SLOT_GB='0.001',
                  PATH='%s:%s' % (bin_dir, os.environ['PATH']))
    result.update(extra)
    return result


def run(args, environment, timeout=60):
    return subprocess.run([CPUSLOT, *args], env=environment, text=True, capture_output=True, timeout=timeout)


def job(log, secs, tag, started=None):
    return ['--', PY, '-I', str(JOB), str(log), str(secs), str(tag)] + ([str(started)] if started else [])


def rows(log):
    return [(tag, float(s), float(e), int(k)) for tag, s, e, k in (line.split() for line in open(log))]


def peak_slots(records):
    events = sorted([(s, k) for _, s, _, k in records] + [(e, -k) for _, _, e, k in records])
    current = peak = 0
    for _, delta in events:
        current += delta
        peak = max(peak, current)
    return peak


def status(slot_dir):
    out = run(['--status'], env(slot_dir)).stdout
    found = re.match(r'pool (\d+), in use (\d+), free (\d+), jobs (\d+), memory available [\d.]+ GB$', out.strip())
    if not found:
        sys.exit('FAIL: status line has the documented shape: %r' % out)
    return tuple(int(n) for n in found.groups())


def wait_all(procs, timeout=120):
    deadline = time.time() + timeout
    return [p.wait(timeout=max(1, deadline - time.time())) for p in procs]


def two_jobs_share_the_pool():
    d, log = fresh_dir(), root / 'share.log'
    procs = [subprocess.Popen([CPUSLOT, *job(log, 2, i)], env=env(d), stderr=subprocess.DEVNULL) for i in range(2)]
    check(wait_all(procs) == [0, 0], 'two concurrent jobs exit 0')
    records = rows(log)
    check(len(records) == 2, 'both jobs ran')
    check(sorted(k for *_, k in records) == [POOL // 2, POOL // 2], 'each job gets the default max of half the pool: %r' % records)
    check(max(s for _, s, _, _ in records) < min(e for _, _, e, _ in records), 'the two jobs overlap')
    check(peak_slots(records) <= POOL, 'two jobs never hold more than the pool')


def full_pool_makes_a_job_wait():
    d, log, started = fresh_dir(), root / 'wait.log', root / 'wait.started'
    first = subprocess.Popen([CPUSLOT, '--max', str(POOL), *job(log, 2, 'first', started)], env=env(d), stderr=subprocess.DEVNULL)
    wait_until(started.exists, 'first job started', 30)
    second = subprocess.Popen([CPUSLOT, *job(log, 0, 'second')], env=env(d), stderr=subprocess.PIPE, text=True)
    _, err = second.communicate(timeout=60)
    check(wait_all([first]) == [0] and second.returncode == 0, 'both jobs exit 0')
    check('waiting' in err, 'the waiting job says so on stderr: %r' % err)
    by_tag = {tag: (s, e) for tag, s, e, _ in rows(log)}
    check(by_tag['second'][0] >= by_tag['first'][1], 'the waiting job starts after the first one ends')


def orphan_keeps_slots_after_kill():
    d = fresh_dir()
    stop = root / 'stop-orphan'
    orphan = '(while [ ! -e %s ]; do sleep 0.05; done) & echo $!; wait' % stop
    parent = subprocess.Popen([CPUSLOT, '--max', str(POOL), '--', 'sh', '-c', orphan],
                              env=env(d), stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True)
    parent.stdout.readline()
    parent.kill()
    parent.wait()
    check(status(d)[1:4] == (POOL, 0, 1), 'the orphan still holds every slot and the job after kill -9')
    stop.touch()
    wait_until(lambda: status(d)[1] == 0, 'slots return when the orphan exits', 15)
    check(status(d)[1:4] == (0, POOL, 0), 'all slots and the job registration are free')


def holder(d, name, slots):
    started, stop = root / (name + '.started'), root / (name + '.stop')
    proc = subprocess.Popen([CPUSLOT, '--max', str(slots), '--', 'sh', '-c',
                             'touch %s; while [ ! -e %s ]; do sleep 0.05; done' % (started, stop)],
                            env=env(d), stderr=subprocess.DEVNULL)
    wait_until(started.exists, name + ' started', 30)
    return proc, stop


def share_counts_running_jobs():
    d = fresh_dir()
    first, stop = holder(d, 'share-one', 1)
    result = run(['--max', str(POOL), '--', 'sh', '-c', 'echo $CPUSLOT_N'], env(d))
    stop.touch()
    check(wait_all([first]) == [0], 'first job exits 0')
    check(result.stdout == '%d\n' % math.ceil(POOL / 2), 'a second job takes ceil(pool / 2) although more slots are free: %r' % result.stdout)


def memory_limits_slots():
    result = run(['--max', str(POOL), '--', 'sh', '-c', 'echo $CPUSLOT_N'], env(fresh_dir(), CPUSLOT_MEM_PER_SLOT_GB='1000000'))
    check(result.stdout == '1\n', 'too little memory per slot leaves only --min: %r' % result.stdout)


def waiting_jobs_go_in_arrival_order():
    d, log = fresh_dir(), root / 'order.log'
    hold, stop = holder(d, 'order-holder', POOL)
    smalls = ['small-%d' % i for i in range(8)]
    procs = []
    for tag, lo in [('big', POOL)] + [(tag, 1) for tag in smalls]:
        err = root / ('order-%s.err' % tag)
        with open(err, 'w') as f:
            procs.append(subprocess.Popen([CPUSLOT, '--min', str(lo), '--max', str(lo), *job(log, 0.2, tag)],
                                          env=env(d), stderr=f))
        wait_until(lambda: 'waiting' in err.read_text(), tag + ' is waiting', 30)
        time.sleep(0.1)
    time.sleep(0.5)
    stop.touch()
    check(wait_all([hold] + procs) == [0] * len(procs + [hold]), 'every job exits 0')
    starts = {tag: s for tag, s, _, _ in rows(log)}
    check(all(starts['big'] <= starts[tag] for tag in smalls),
          'the job that needs the whole pool runs before later small jobs: %r' % starts)


def many_mixed_jobs():
    d, log = fresh_dir(), root / 'many.log'
    rng = random.Random(1)
    bounds, procs = {}, []
    for i in range(3 * POOL):
        lo = rng.choice([1, 1, 2, POOL])
        hi = max(lo, rng.choice([1, 2, POOL, 2 * POOL]))
        bounds[str(i)] = (lo, min(hi, POOL))
        procs.append(subprocess.Popen([CPUSLOT, '--min', str(lo), '--max', str(hi), *job(log, rng.uniform(0.1, 0.5), i)],
                                      env=env(d), stderr=subprocess.DEVNULL))
    check(wait_all(procs) == [0] * len(procs), 'every job exits 0')
    records = rows(log)
    check(len(records) == 3 * POOL, 'every job ran')
    check(all(bounds[tag][0] <= k <= bounds[tag][1] for tag, _, _, k in records), 'each k lies within --min and --max')
    check(peak_slots(records) <= POOL, 'jobs never hold more than the pool: %d' % peak_slots(records))


def nested_calls_do_not_block():
    result = run(['--max', str(POOL), '--', CPUSLOT, '--', CPUSLOT, '--', 'sh', '-c', 'echo $CPUSLOT_N'], env(fresh_dir()), timeout=20)
    check(result.returncode == 0 and result.stdout == '%d\n' % POOL, 'three nested calls run in the outer slots: %r' % (result,))
    check(result.stderr.count('running with') == 1, 'only the outer call takes slots')


def jobs_get_default_max_while_status_runs():
    d = fresh_dir()
    stop = root / 'stop-status'
    loop = 'while [ ! -e %s ]; do %s --status >/dev/null 2>&1; done' % (stop, CPUSLOT)
    loops = [subprocess.Popen(['sh', '-c', loop], env=env(d)) for _ in range(2)]
    try:
        ks = [re.search(r'running with (\d+) of', run(['--', 'true'], env(d)).stderr).group(1) for _ in range(20)]
    finally:
        stop.touch()
        wait_all(loops)
    check(set(ks) == {str(POOL // 2)}, 'every job gets the default max while --status runs: %r' % ks)


def registration_survives_a_sweep_before_the_lock():
    from importlib.machinery import SourceFileLoader
    d = fresh_dir()
    saved = dict(os.environ)
    os.environ.update(env(d))
    try:
        mod = SourceFileLoader('cpuslot_under_test', CPUSLOT).load_module()
        os.makedirs(os.path.join(d, 'jobs'))
        real_open_lock, swept = mod.open_lock, []

        def open_lock_then_sweep(path):
            fd = real_open_lock(path)
            if os.path.basename(os.path.dirname(path)) == 'jobs' and not swept:
                swept.append(mod.live_jobs())
            return fd

        mod.open_lock = open_lock_then_sweep
        held = mod.acquire(1, 1)
        check(swept == [0], 'a sweep between creating the job file and locking it ran and saw no live job')
        check(mod.live_jobs() == 1, 'the job is still counted after a sweep removed its file before the lock')
        for fd in held:
            os.close(fd)
    finally:
        os.environ.clear()
        os.environ.update(saved)


def pipe_and_exit_codes():
    d = fresh_dir()
    result = run(['--', 'bash', '-c', 'yes | head -n1 >/dev/null; echo ${PIPESTATUS[*]}'], env(d))
    check(result.stdout == '141 0\n', 'SIGPIPE stops the writer in a pipeline: %r' % result.stdout)
    check(run(['--', 'sh', '-c', 'exit 7'], env(d)).returncode == 7, 'the exit code passes through')
    check(run(['--', 'cpuslot-test-no-such-command'], env(d)).returncode == 127, 'a missing command exits 127')
    not_executable = root / 'not-executable'
    not_executable.write_text('#!/bin/sh\n')
    check(run(['--', str(not_executable)], env(d)).returncode == 126, 'a command that is not executable exits 126')


def invalid_input_fails_without_running():
    d, marker = fresh_dir(), root / 'marker'
    touch = ['--', 'touch', str(marker)]
    blocker = root / 'a-file'
    blocker.write_text('')
    cases = [
        (['--min', '3', '--max', '2', *touch], {}),
        (['--min', str(POOL + 1), '--max', str(POOL + 1), *touch], {}),
        (['--min', '0', *touch], {}),
        (['--max', 'x', *touch], {}),
        (['--bogus', *touch], {}),
        (['--'], {}),
        (['touch', str(marker)], {}),
        ([], {}),
        (touch, {'CPUSLOT_DIR': 'relative/dir'}),
        (touch, {'CPUSLOT_DIR': str(blocker / 'dir')}),
        (touch, {'CPUSLOT_POOL': '0'}),
        (touch, {'CPUSLOT_POOL': 'many'}),
        (touch, {'CPUSLOT_MEM_PER_SLOT_GB': '-1'}),
    ]
    for args, extra in cases:
        result = run(args, env(d, **extra))
        check(result.returncode != 0 and not marker.exists(), 'rejected without running: %r %r -> %d' % (args, extra, result.returncode))
    check(run(['--', 'true'], env(d)).returncode == 0, 'the first call records the pool')
    result = run(touch, env(d, CPUSLOT_POOL=str(POOL - 1)))
    check(result.returncode != 0 and not marker.exists(), 'a different CPUSLOT_POOL for the same directory is rejected')


def child_environment():
    show = ('import os; print(repr([os.environ.get(n) for n in ("CPUSLOT_N", "VITEST_MAX_WORKERS", "REINLOOM_TEST_WORKERS",'
            ' "MAKEFLAGS", "CARGO_BUILD_JOBS", "GOMAXPROCS", "NIX_CONFIG")] + [os.nice(0)]))')
    base_nice = os.nice(0)
    for k, extra, makeflags, nix_config in [
        (4, {}, '-j4', 'max-jobs = 2\ncores = 2\n'),
        (3, {'MAKEFLAGS': '-s', 'NIX_CONFIG': 'warn-dirty = false'}, '-s -j3', 'warn-dirty = false\nmax-jobs = 2\ncores = 2\n'),
        (1, {}, '-j1', 'max-jobs = 1\ncores = 1\n'),
    ]:
        result = run(['--max', str(k), '--', PY, '-I', '-c', show], env(fresh_dir(), **extra))
        expected = [str(k)] * 3 + [makeflags] + [str(k)] * 2 + [nix_config, min(19, base_nice + 10)]
        check(result.returncode == 0 and ast.literal_eval(result.stdout) == expected, 'child environment for k=%d: %r' % (k, result.stdout))


for test in [two_jobs_share_the_pool, full_pool_makes_a_job_wait, orphan_keeps_slots_after_kill, share_counts_running_jobs,
             memory_limits_slots, waiting_jobs_go_in_arrival_order, many_mixed_jobs,
             nested_calls_do_not_block, jobs_get_default_max_while_status_runs, registration_survives_a_sweep_before_the_lock,
             pipe_and_exit_codes,
             invalid_input_fails_without_running, child_environment]:
    before = checks
    test()
    print('ok %s (%d checks)' % (test.__name__, checks - before))
print('cpuslot tests: %d checks passed' % checks)
