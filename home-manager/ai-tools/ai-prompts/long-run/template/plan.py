"""Schedule items.md and gate its launch. Usage: plan.py ready|stats|lint [ID prefix], plan.py rehearse <ID> <base> <tree>

Item line: `- [ ] ID | name | run: - | needs: A,B | after: C | paths: repo/dir,repo/file | check: ...`
needs: must be done first; a skipped one skips this item. after: must be done or skipped first.
Both name earlier lines only, so the order has no cycle. An open item whose run is not `-` is running.
ready prints START lines that may all begin now and SKIP lines for items whose need was skipped.
With nothing to start or skip, WAIT names the running items that hold up the rest: reset the run of a dead one to `-`.
lint runs once, before the launch. It exits 1 unless README.md, brief.md and preregistration.md are filled in, every requirement of
README.md belongs to a card, and every open item has a card items/<ID>.md that a cheap model can follow without guessing, a wrong
artifact for each requirement, and a passing last rehearsal that still matches the card, its requirements, the check, and their files.
rehearse judges plain directories: <base> without the work, <tree> with the work a cheap model did from the card alone. For an item
that names others in needs or after, <base> holds their work. <tree> may differ from <base> only inside the item's paths, and the
card's patches must apply to <base> within the same limit. The check runs on copies, with PLAN_TREE set to the copy. It must fail on
<base>, pass on <tree> together with the card's gate, and fail on <tree> plus each wrong/<ID>/<requirement>*.patch. The result goes to
rehearsal.jsonl and holds until the item, an item it waits for, or a file of the plan folder that its card names changes.
stats prints the item count, the longest chain, and the widest set of items at one depth.
Exit 2: a malformed line, an unknown or later dependency, or no items."""
import filecmp, hashlib, json, os, pathlib, re, shutil, subprocess, sys, tempfile, time

MARK = {' ': 'open', 'x': 'done', 'X': 'done', '-': 'skipped'}
LINE = re.compile(r'^- \[([ xX-])\] ([^|]+?) *\| *([^|]*)((?:\|(?! *check:)[^|]*)*)\| *check: *(\S.*)')

def fail(message):
    sys.exit(print(f'plan.py: {message}', file=sys.stderr) or 2)

def parse(text):
    items = []
    for line in text.splitlines():
        if not re.match(r'\s*([-*+]|\d+[.)])\s*\[', line): continue
        m = LINE.match(line)
        if not m: fail(f'malformed line: {line}')
        fields = dict((k.strip(), v.strip()) for k, _, v in (f.partition(':') for f in m[4].split('|') if f.strip()))
        listed = lambda k: [x.strip() for x in fields.get(k, '').split(',') if x.strip() not in ('', '-')]
        status = MARK[m[1]]
        if status == 'open' and fields.get('run', '-') != '-': status = 'running'
        items.append(dict(id=m[2], status=status, needs=listed('needs'), after=listed('after'), paths=listed('paths'), check=m[5].strip()))
    if not items: fail('no items')
    seen = set()
    for i in items:
        for d in i['needs'] + i['after']:
            if d not in seen: fail(f'{i["id"]} depends on {d}, which is not an earlier item')
        if i['id'] in seen: fail(f'duplicate {i["id"]}')
        seen.add(i['id'])
    return items

def clash(a, b):
    parts = lambda p: pathlib.PurePosixPath(p).parts
    return any(x[:len(y)] == y or y[:len(x)] == x
               for x in map(parts, a['paths']) for y in map(parts, b['paths']))

def ready(items):
    status = {i['id']: i['status'] for i in items}
    busy, chosen = [i for i in items if i['status'] == 'running'], []
    for i in items:
        if i['status'] == 'open' and all(status[d] == 'done' for d in i['needs']) \
                and all(status[d] in ('done', 'skipped') for d in i['after']) \
                and not any(clash(i, j) for j in busy + chosen):
            chosen.append(i)
    return chosen

SECTIONS = ('目的', '触るファイル', '前提', '手順', '判定', 'つまずいたとき')
VAGUE = re.compile(r'TBD|TODO|適宜|必要に応じて|適切に|うまく')

HEADINGS = {
    'README.md': ('目的', '要件', '作業ディレクトリ', '完了の定義', '起動前に決めたこと', '制約と行わないこと'),
    'brief.md': ('許可一覧', '判断', 'round の進め方', '着地', '終わり方', '担当への注意'),
    'preregistration.md': ('仮説', '上限（達しても人を待たない）', '管理限界'),
}
BLANK = re.compile(r'<[^<>`\n]*[ぁ-んァ-ヶ一-龠][^<>`\n]*>')

CODE = re.compile(r'^```.*?^```|`[^`\n]*`', re.M | re.S)
RUN_WRITES = re.compile(r'(README|items|progress|pending|control-limits|log-.*|decisions-.*)\.md$|rehearsal\.jsonl$')

def sections(text):
    return dict((h.strip(), b.strip()) for h, _, b in (p.partition('\n') for p in re.split(r'^## ', text, flags=re.M)[1:]))

def field(card, name):
    m = re.search(rf'^{name}: *(\S.*)$', card, re.M)
    return m[1].strip() if m else ''

def requirements(folder):
    path = folder / 'README.md'
    return dict(re.findall(r'^- (R-\d+)：(.*)$', sections(path.read_text()).get('要件', ''), re.M)) if path.is_file() else {}

def command(card, name):
    m = re.fullmatch(r'`([^`]+)`', field(card, name))
    return m[1] if m else ''

def owned(card):
    return re.findall(r'R-\d+', field(card, 'requirements'))

def wrong(folder, item, requirement=''):
    found = sorted((folder / 'wrong' / item['id']).glob('*.patch'))
    return [p for p in found if not requirement or re.match(rf'{requirement}(?!\d)', p.name)]

def patches(folder, card):
    return [folder / m for m in dict.fromkeys(re.findall(r'patches/[\w./-]+\.patch', card))]

def digest(folder, item, items):
    card = folder / 'items' / f'{item["id"]}.md'
    used = {card, *patches(folder, card.read_text()), *wrong(folder, item)}
    used |= {p for p in (folder / 'checks').rglob('*') if p.is_file() and '__pycache__' not in p.parts}
    named = {(folder / w.rstrip('.')).resolve() for w in re.findall(r'[\w./~-]+', item['check'] + '\n' + card.read_text(), re.A)}
    used |= {p for p in named if p.is_file() and folder in p.parents and not RUN_WRITES.match(p.name)}
    texts = requirements(folder)
    parts = [item['check'], *item['paths'], *(texts.get(r, '') for r in owned(card.read_text()))]
    parts += [digest(folder, i, items) for i in items if i['id'] in item['needs'] + item['after'] and (folder / 'items' / f'{i["id"]}.md').is_file()]
    for p in sorted(used):
        parts += [str(p.relative_to(folder)), f'{hashlib.sha256(p.read_bytes()).hexdigest()} {os.access(p, os.X_OK)}' if p.is_file() else '']
    return hashlib.sha256('\0'.join(parts).encode()).hexdigest()

def strays(base, tree, item):
    """Paths that differ between the two trees and lie outside the item's paths."""
    def files(root):
        for d, names, leaves in os.walk(root):
            names[:] = [n for n in names if n not in ('.git', '.jj') and not os.path.islink(os.path.join(d, n))] \
                + [n for n in names if os.path.islink(os.path.join(d, n)) and leaves.append(n)]
            for n in leaves: yield os.path.relpath(os.path.join(d, n), root)
    def same(a, b):
        if not os.path.lexists(a) or not os.path.lexists(b) or os.path.islink(a) != os.path.islink(b): return False
        if os.path.islink(a): return os.readlink(a) == os.readlink(b)
        return os.access(a, os.X_OK) == os.access(b, os.X_OK) and filecmp.cmp(a, b, shallow=False)
    allowed = [pathlib.PurePosixPath(p).parts[1:] for p in item['paths']]
    inside = lambda f: any(pathlib.PurePosixPath(f).parts[:len(a)] == a for a in allowed)
    return sorted(f for f in {*files(base), *files(tree)} if not inside(f) and not same(base / f, tree / f))

def lint_folder(folder, items):
    found = []
    for name, headings in HEADINGS.items():
        path = folder / name
        if not path.is_file(): found.append(f'{name} is missing'); continue
        text = path.read_text(); have = sections(text)
        found += [f'{name}: no section {h}' for h in headings if not have.get(h)]
        found += [f'{name}: not filled in: {m[0]}' for m in BLANK.finditer(CODE.sub('', text))]
        if name == 'brief.md': found += [f'{name}: not filled in: {m[0]}' for g in re.findall(r'^- G-.*$', text, re.M) for m in BLANK.finditer(g)]
        if name == 'README.md':
            listing = re.search(r'^\s*([-*+]|\d+[.)])\s.*|^\W*[A-Z]*R-\d.*', have.get('要件', ''), re.M | re.S)
            rows = [x for x in listing[0].splitlines() if x.strip()] if listing else []
            found += [f'{name}: 要件 takes only lines `- R-01：...`: {x.strip()}' for x in rows if not re.match(r'- R-\d+：', x)]
            names = re.findall(r'^- (R-\d+)：', '\n'.join(rows), re.M)
            found += [f'{name}: {r} is written twice' for r in sorted(set(names)) if names.count(r) > 1]
    cards = [p.read_text() for i in items if (p := folder / 'items' / f'{i["id"]}.md').is_file()]
    listed, held = requirements(folder), {r for c in cards for r in owned(c)}
    if not listed: found.append('README.md: 要件 lists no `- R-01：...`')
    found += [f'{r} belongs to no card' for r in listed if r not in held]
    return found + [f'{r} is not in README.md' for r in sorted(held - set(listed))]

def lint(folder, item, items):
    path = folder / 'items' / f'{item["id"]}.md'
    if not path.is_file(): return [f'{path} is missing']
    card = path.read_text(); parts = sections(card)
    found = [f'no section {s}' for s in SECTIONS if not parts.get(s)]
    if not re.search(r'^model: (cheap|strong)$', card, re.M): found.append('no line `model: cheap` or `model: strong`')
    if not re.search(r'^1\. ', parts.get('手順', ''), re.M): found.append('手順 is not numbered')
    found += [f'{s} names no command or file' for s in ('前提', '手順', '判定') if parts.get(s) and '`' not in parts[s]]
    found += [f'vague: {m[0]}' for m in [*BLANK.finditer(card), *VAGUE.finditer(CODE.sub('', card))]]
    if not item['paths']: found.append('the item line has no paths')
    found += [f'paths takes <repo>/<path>: {p}' for p in item['paths'] if len(pathlib.PurePosixPath(p).parts) < 2]
    if not command(card, 'gate'): found.append('no line gate: with one command in backticks, the CI of the repository or its checks that read the changed files')
    if not owned(card): found.append('no line `requirements: R-01`')
    excused = field(card, 'no-wrong')
    found += [f'no wrong/{item["id"]}/{r}.patch' for r in owned(card) if not wrong(folder, item, r) and not re.search(rf'{r}(?!\d)', excused)]
    found += [f'{p.relative_to(folder)} is missing' for p in patches(folder, card) if not p.is_file()]
    held = [re.sub(r'^((?:---|\+\+\+) [^\t\n]*)\t.*$', r'\1', p.read_text(errors='replace'), flags=re.M) for p in wrong(folder, item)]
    if len(set(held)) < len(held): found.append('two wrong artifacts are the same patch')
    records = folder / 'rehearsal.jsonl'
    last = [r for r in map(json.loads, records.read_text().splitlines()) if r['id'] == item['id']][-1:] if records.is_file() else []
    if reason := field(card, 'rehearse'):
        if not re.match(r'no（.+）$', reason): found.append('`rehearse:` takes only `no（<reason>）`')
    elif not last: found.append('never rehearsed')
    elif last[0]['why']: found.append(f'the last rehearsal failed: {last[0]["why"][0]}')
    elif last[0]['digest'] != digest(folder, item, items): found.append('changed since its rehearsal')
    return [f'{item["id"]}: {x}' for x in found]

def judge(line, tree):
    r = subprocess.run(['bash', '-c', line], cwd=tree, env={**os.environ, 'PLAN_TREE': str(tree)}, stdin=subprocess.DEVNULL,
                       stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, errors='replace')
    return r.returncode, r.stdout[-600:].strip()

def rehearse(folder, item, items, base, tree):
    card = (folder / 'items' / f'{item["id"]}.md').read_text()
    before, gate, why = digest(folder, item, items), command(card, 'gate'), []
    if not gate: fail(f'{item["id"]}: no gate line')
    why += [f'the work changes {f}, outside paths' for f in strays(base, tree, item)[:5]]
    with tempfile.TemporaryDirectory() as d:
        root = pathlib.Path(d).resolve()
        def copy(source, name):
            shutil.copytree(source, root / name, symlinks=True); return root / name
        def apply(patch, target):
            r = subprocess.run(['patch', '-N', '-p1', '-s', '-d', target, '-i', patch], stdin=subprocess.DEVNULL, capture_output=True, text=True)
            if r.returncode: why.append(f'{patch.name} does not apply: {(r.stdout + r.stderr).strip()}')
            return not r.returncode
        if patches(folder, card):
            fresh = copy(base, 'fresh')
            for patch in patches(folder, card): apply(patch, fresh)
            why += [f'the patches of the card change {f}, outside paths' for f in strays(base, fresh, item)[:5]]
        code, out = judge(item['check'], copy(base, 'base'))
        if code == 0: why.append('the check passes without the work')
        if code in (126, 127): why.append(f'the check cannot run without the work: {out}')
        work = copy(tree, 'work')
        for name, line in (('check', item['check']), ('gate', gate)):
            code, out = judge(line, work)
            if code: why.append(f'the {name} fails on the work, exit {code}: {out}')
        for n, patch in enumerate(wrong(folder, item) if not why else []):
            target = copy(tree, f'wrong{n}')
            if apply(patch, target) and judge(item['check'], target)[0] == 0: why.append(f'the check accepts {patch.name}')
    if digest(folder, item, items) != before: why.append('the card or its files changed during the rehearsal')
    with (folder / 'rehearsal.jsonl').open('a') as f:
        f.write(json.dumps(dict(id=item['id'], at=time.strftime('%Y-%m-%dT%H:%M:%S%z'), digest=before, why=why), ensure_ascii=False) + '\n')
    return why

def main():
    command, arguments = (sys.argv[1:2] or [''])[0], sys.argv[2:]
    if command not in ('ready', 'stats', 'lint', 'rehearse') or (len(arguments) != 3 if command == 'rehearse' else len(arguments) > 1): fail(__doc__)
    folder = pathlib.Path(__file__).resolve().parent
    items = parse((folder / 'items.md').read_text())
    if command == 'rehearse':
        item = next((i for i in items if i['id'] == arguments[0]), None) or fail(f'no item {arguments[0]}')
        base, tree = (pathlib.Path(a).resolve() for a in arguments[1:])
        if not base.is_dir() or not tree.is_dir() or base == tree: fail('<base> and <tree> must be two directories')
        why = rehearse(folder, item, items, base, tree)
        print('\n'.join(why) or f'{item["id"]}: rehearsed'); sys.exit(bool(why))
    prefix = arguments[0] if arguments else ''
    if command == 'lint':
        chosen = [i for i in items if i['id'].startswith(prefix) and i['status'] == 'open'] or fail(f'no open item starts with {prefix}')
        found = lint_folder(folder, items) + [x for i in chosen for x in lint(folder, i, items)]
        for i in chosen:
            card = folder / 'items' / f'{i["id"]}.md'
            for name in ('rehearse', 'no-wrong'):
                if card.is_file() and (reason := field(card.read_text(), name)): print(f'UNPROVEN: {i["id"]} {name}: {reason}')
        print('\n'.join(found) or f'{len(chosen)} items may start'); sys.exit(bool(found))
    if command == 'ready':
        status = {i['id']: i['status'] for i in items}
        for i in items:
            lost = [d for d in i['needs'] if status[d] == 'skipped']
            if i['status'] == 'open' and lost and i['id'].startswith(prefix): print(f'SKIP: {i["id"]} needs {",".join(lost)}')
        start = [i for i in ready(items) if i['id'].startswith(prefix)]
        for i in start: print(f'START: {i["id"]}')
        held = [i['id'] for i in items if i['status'] == 'running']
        if held and not start: print(f'WAIT: {",".join(held)}')
    else:
        depth = {}
        for i in items: depth[i['id']] = 1 + max((depth[d] for d in i['needs'] + i['after']), default=0)
        levels = list(depth.values())
        print(f'{len(items)} items, longest chain {max(levels)}, widest level {max(map(levels.count, levels))}')

if __name__ == '__main__': main()
