"""Compare plan.py's ready set with the one Lean proves safe (ai-prompts proofs/Parallel.lean), for every plan of three
items. The proven table is held as its SHA-256; the plan folder that introduced it kept the rows."""
import hashlib, importlib.util, itertools, sys
spec = importlib.util.spec_from_file_location('plan', sys.argv[1]); plan = importlib.util.module_from_spec(spec); spec.loader.exec_module(plan)
pair = lambda i, j: {1: 0, 2: 1, 3: 2}[i + j]
mark = {'o': ('[ ]', '-'), 'r': ('[ ]', 'run.1'), 'd': ('[x]', '-'), 's': ('[-]', '-')}
got_rows = []
for m, st in itertools.product(range(512), map(''.join, itertools.product('ords', repeat=3))):
    bit = lambda k: m >> k & 1
    lines = []
    for i in range(3):
        dep = lambda off: ','.join(f'I{d}' for d in range(i) if bit(off + pair(i, d))) or '-'
        paths = ','.join([f'own/{i}'] + [f'shared/{pair(i, j)}' + ('/sub' if i > j else '') for j in range(3) if j != i and bit(6 + pair(i, j))])
        lines.append(f'- {mark[st[i]][0]} I{i} | x | run: {mark[st[i]][1]} | needs: {dep(0)} | after: {dep(3)} | paths: {paths} | check: a | b')
    got = ','.join(i['id'][1:] for i in plan.ready(plan.parse('\n'.join(lines))))
    got_rows.append(f'{m} {st} {got}'.rstrip())
same = hashlib.sha256(('\n'.join(got_rows) + '\n').encode()).hexdigest() == '868e662cd481146ae548f4f92e69153820e8c1c27a5d720b30473b706ccd9e86'
print(f'{len(got_rows)} plans, matches the proven ready sets: {same}'); sys.exit(not same)
