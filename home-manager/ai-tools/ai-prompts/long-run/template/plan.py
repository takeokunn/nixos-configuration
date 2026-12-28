"""Schedule items.md. Usage: plan.py ready|stats|lint [ID prefix]

Item line: `- [ ] ID | name | run: - | needs: A,B | after: C | paths: repo/dir,repo/file | check: ...`
needs: must be done first; a skipped one skips this item. after: must be done or skipped first.
Both name earlier lines only, so the order has no cycle. An open item whose run is not `-` is running.
ready prints START lines that may all begin now and SKIP lines for items whose need was skipped.
With nothing to start or skip, WAIT names the running items that hold up the rest: reset the run of a dead one to `-`.
lint exits 1 unless every item has a card items/<ID>.md that a cheap model can follow without guessing.
stats prints the item count, the longest chain, and the widest set of items at one depth.
Exit 2: a malformed line, an unknown or later dependency, or no items."""
import pathlib, re, sys

MARK = {' ': 'open', 'x': 'done', 'X': 'done', '-': 'skipped'}
LINE = re.compile(r'^- \[([ xX-])\] ([^|]+?) *\| *([^|]*)((?:\|(?! *check:)[^|]*)*)\| *check: *\S')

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
        items.append(dict(id=m[2], status=status, needs=listed('needs'), after=listed('after'), paths=listed('paths')))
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
VAGUE = re.compile(r'<[^<>`\n]*[ぁ-んァ-ヶ一-龠][^<>`\n]*>|TBD|TODO|適宜|必要に応じて|適切に|うまく')

def lint(folder, item):
    card = folder / 'items' / f'{item["id"]}.md'
    if not card.is_file(): return [f'{card} is missing']
    text = card.read_text()
    parts = dict((h.strip(), b.strip()) for h, _, b in (p.partition('\n') for p in re.split(r'^## ', text, flags=re.M)[1:]))
    found = [f'no section {s}' for s in SECTIONS if not parts.get(s)]
    if not re.search(r'^model: (cheap|strong)$', text, re.M): found.append('no line `model: cheap` or `model: strong`')
    if not re.search(r'^1\. ', parts.get('手順', ''), re.M): found.append('手順 is not numbered')
    found += [f'{s} names no command or file' for s in ('前提', '手順', '判定') if parts.get(s) and '`' not in parts[s]]
    found += [f'vague: {m[0]}' for m in VAGUE.finditer(text)]
    if not item['paths']: found.append('the item line has no paths')
    return [f'{item["id"]}: {x}' for x in found]

def main():
    if len(sys.argv) not in (2, 3) or sys.argv[1] not in ('ready', 'stats', 'lint'): fail(__doc__)
    items = parse((pathlib.Path(__file__).resolve().parent / 'items.md').read_text())
    prefix = sys.argv[2] if len(sys.argv) == 3 else ''
    if sys.argv[1] == 'lint':
        found = [x for i in items if i['id'].startswith(prefix) for x in lint(pathlib.Path(__file__).resolve().parent, i)]
        print('\n'.join(found) or f'{len(items)} items have complete cards'); sys.exit(bool(found))
    if sys.argv[1] == 'ready':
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
