"""plan.py lint starts a plan only when it is filled in, covered, and rehearsed; rehearse rejects each way a check can lie."""
import concurrent.futures, pathlib, shutil, subprocess, sys, tempfile
CARD = """# I-01：例

model: cheap
requirements: R-01
gate: `test ! -e broken`

## 目的

ファイル a がある。

## 触るファイル

a

## 前提

`test ! -e a` が exit 0。

## 手順

1. `patch -p1 -i patches/I-01.patch`

## 判定

`grep -qx good a` が exit 0。

## つまずいたとき

どれにも当たらない：出力をそのまま進行役に返す
"""
CHECK = 'grep -qx good "${PLAN_TREE:-.}/a"'
LINE = f'- [ ] I-01 | a | run: - | needs: - | after: - | paths: repo/a | check: {CHECK}'
README = ''.join(f'## {h}\n\n本文\n\n' for h in ('目的', '作業ディレクトリ', '完了の定義', '起動前に決めたこと', '制約と行わないこと')) + '## 要件\n\n- R-01：a が good\n'
BRIEF = ''.join(f'## {h}\n\n本文\n\n' for h in ('許可一覧', '判断', 'round の進め方', '着地', '終わり方', '担当への注意'))
PREREG = ''.join(f'## {h}\n\n本文\n\n' for h in ('仮説', '上限（達しても人を待たない）', '管理限界'))
GOOD = '--- /dev/null\n+++ b/a\n@@ -0,0 +1 @@\n+good\n'
WRONG = '--- a/a\n+++ b/a\n@@ -1 +1 @@\n-good\n+bad\n'
PLAN = {'README.md': README, 'brief.md': BRIEF, 'preregistration.md': PREREG, 'items.md': LINE + '\n', 'items/I-01.md': CARD,
        'patches/I-01.patch': GOOD, 'wrong/I-01/R-01.patch': WRONG}

def run(folder, *arguments):
    r = subprocess.run([sys.executable, '-I', folder / 'plan.py', *arguments], capture_output=True, text=True); return r.returncode, r.stdout

def case(changes={}, after={}, tree={'a': 'good\n'}, base={}, rehearse=True):
    """The results of rehearse and of lint for the complete plan with `changes`, then `after` applied once rehearsed."""
    with tempfile.TemporaryDirectory() as d:
        d = pathlib.Path(d); shutil.copy(sys.argv[1], d / 'plan.py')
        def write(root, files):
            root.mkdir(exist_ok=True)
            for name, text in files.items():
                (root / name).parent.mkdir(parents=True, exist_ok=True)
                (root / name).unlink(missing_ok=True) if text is None else (root / name).write_text(text)
        write(d, {**PLAN, **changes}); write(d / 'base', base); write(d / 'tree', tree)
        first = run(d, 'rehearse', 'I-01', d / 'base', d / 'tree') if rehearse else (None, '')
        write(d, after); return first, run(d, 'lint')

card = lambda a, b: {'items/I-01.md': CARD.replace(a, b)}
line = lambda a, b: {'items.md': LINE.replace(a, b) + '\n'}
bad, count = [], 0
def expect(name, ok):
    global count
    count += 1
    if not ok: bad.append(name)

def table(rows, judge):
    """Run each row's case side by side; a row is its name, the arguments of case, and what judge needs."""
    with concurrent.futures.ThreadPoolExecutor(8) as pool:
        for row, result in zip(rows, pool.map(lambda row: case(**row[1]), rows)): expect(row[0], judge(*result, *row[2:]))

first, lint = case()
expect('complete plan', first[0] == 0 and lint == (0, '1 items may start\n'))
table([(name, dict(after=after), message) for name, after, message in [
    ('missing card', {'items/I-01.md': None}, 'is missing'), ('no model', card('model: cheap\n', ''), 'no line `model'),
    ('no steps', card('1. `patch -p1 -i patches/I-01.patch`', ''), 'no section 手順'), ('unnumbered', card('1. `patch', '`patch'), 'not numbered'),
    ('no command', card('`grep -qx good a`', '確かめる'), '判定 names no command'), ('placeholder', card('ファイル a がある', '<結果を書く>'), 'vague'),
    ('vague', card('ファイル a がある', '適宜直す'), 'vague'), ('no failures', {'items/I-01.md': CARD.split('## つまずいたとき')[0]}, 'no section つまずいたとき'),
    ('no paths', line('paths: repo/a', 'paths: -'), 'no paths'), ('no gate', card('gate: `test ! -e broken`\n', ''), 'no line gate'),
    ('no requirement on the card', card('requirements: R-01\n', ''), 'no line `requirements'), ('no wrong artifact', {'wrong/I-01/R-01.patch': None}, 'no wrong/I-01/R-01.patch'),
    ('wrong artifact of another requirement', {'wrong/I-01/R-01.patch': None, 'wrong/I-01/R-011.patch': WRONG}, 'no wrong/I-01/R-01.patch'),
    ('uncovered requirement', {'README.md': README + '- R-02：b\n'}, 'R-02 belongs to no card'), ('unknown requirement', card('R-01\n', 'R-01, R-09\n'), 'R-09 is not in README.md'),
    ('no requirements', {'README.md': README.replace('- R-01：a が good', '良い')}, '要件 lists no'),
    ('README section', {'README.md': README.replace('## 完了の定義', '## 完了')}, 'README.md: no section 完了の定義'), ('no brief', {'brief.md': None}, 'brief.md is missing'),
    ('blank brief', {'brief.md': BRIEF + '対象：<repo、環境>\n'}, 'brief.md: not filled in'), ('blank limit', {'preregistration.md': PREREG + '<回数> 回\n'}, 'preregistration.md: not filled in'),
    ('unfilled grant', {'brief.md': BRIEF + '- G-01 コマンド：`<コマンド>`\n'}, 'brief.md: not filled in'),
    ('blank command on the card', card('patch -p1 -i patches/I-01.patch', 'cd <作業場所>'), 'vague'),
    ('gate without backticks', card('gate: `test ! -e broken`', 'gate: true'), 'no line gate'), ('two gate commands', card('gate: `test ! -e broken`', 'gate: `true`、`false`'), 'no line gate'),
    ('requirement text changed', {'README.md': README.replace('a が good', 'a が fine')}, 'changed since'),
    ('same wrong artifact twice', {'wrong/I-01/R-01-again.patch': WRONG.replace('a/a', 'a/a\t2026-01-01')}, 'same patch'),
    ('path without a repository', line('paths: repo/a', 'paths: repo/a,b'), 'paths takes <repo>/<path>: b'),
    ('requirement goes on', {'README.md': README + '  ただし b は除く\n'}, '要件 takes only'), ('requirement written twice', {'README.md': README + '- R-01：b\n'}, 'R-01 is written twice'),
    ('missing patch', {'patches/I-01.patch': None}, 'patches/I-01.patch is missing'), ('never rehearsed', {'rehearsal.jsonl': None}, 'never rehearsed'),
    ('card changed', card('ファイル a がある', 'ファイル a が残る'), 'changed since'), ('check changed', line('grep -qx', 'grep -q'), 'changed since'),
    ('patch changed', {'patches/I-01.patch': GOOD + '\n'}, 'changed since'), ('wrong artifact changed', {'wrong/I-01/R-01.patch': WRONG + '\n'}, 'changed since'),
    ('check file added', {'checks/x.sh': 'true\n'}, 'changed since'), ('silent waiver', card('model: cheap\n', 'model: cheap\nrehearse: no\n'), 'takes only'),
    *[(f'requirement written {x!r}', {'README.md': README + x + '\n'}, '要件 takes only') for x in
      ('- R-02: b', '- **R-02**：b', '**R-02**：b', '* R-02：b', '  - R-02：b', '- R-02a：b', '- NFR-02：b', '- b', '1. b')],
    *[(f'{f} without {h}', {f: PLAN[f].replace(f'## {h}\n', '')}, f'{f}: no section {h}') for f in ('README.md', 'brief.md', 'preregistration.md')
      for h in [x[3:] for x in PLAN[f].splitlines() if x.startswith('## ')]],
    *[(f'no {f}', {f: None}, f'{f} is missing') for f in ('README.md', 'preregistration.md')],
]], lambda first, lint, message: first[0] == 0 and lint[0] == 1 and message in lint[1])
table([
    ('check passes without the work', dict(base={'a': 'good\n'}), 'passes without the work'),
    ('check cannot run', dict(changes=line(CHECK, 'no-such-command')), 'cannot run without the work'),
    ('check fails on the work', dict(tree={'a': 'other\n'}), 'the check fails on the work'),
    ('gate fails on the work', dict(tree={'a': 'good\n', 'broken': ''}), 'the gate fails on the work'),
    ('check accepts the wrong artifact', dict(changes=line(CHECK, 'test -e "${PLAN_TREE:-.}/a"')), 'accepts R-01.patch'),
    ('wrong artifact does not apply', dict(changes={'wrong/I-01/R-01.patch': WRONG.replace('good', 'fine')}), 'does not apply'),
    ('work outside paths', dict(tree={'a': 'good\n', 'ab': ''}), 'the work changes ab, outside paths'),
    ('deletion outside paths', dict(base={'c': 'c\n'}), 'the work changes c, outside paths'),
    ('patch does not apply', dict(changes={'patches/I-01.patch': WRONG.replace('good', 'fine')}), 'I-01.patch does not apply'),
    ('check tied to one directory', dict(changes=line(CHECK, 'case $PLAN_TREE in */tree) grep -qx good "$PLAN_TREE/a" && test -d "$PLAN_TREE/../base";; *) false;; esac')), 'the check fails on the work'),
    ('patch outside paths', dict(changes={'patches/I-01.patch': GOOD + GOOD.replace('b/a', 'b/ab')}), 'the patches of the card change ab, outside paths'),
    ('check ignores PLAN_TREE', dict(changes=line(CHECK, 'test -e /')), 'passes without the work'),
], lambda first, lint, message: first[0] == 1 and message in first[1] and lint[0] == 1 and 'rehearsal failed' in lint[1])
for name, after, message in [('unrehearsed with a reason', card('model: cheap\n', 'model: cheap\nrehearse: no（実機が要る）\n'), 'UNPROVEN: I-01 rehearse: no（実機が要る）'),
                             ('code may hold marks', {'brief.md': BRIEF + '```\n<件名>\n```\n`<段階>`\n'}, '1 items may start')]:
    first, lint = case(after=after); expect(name, lint[0] == 0 and message in lint[1])
for name, changes in [('words in commands', card('ファイル a がある', '`grep -rn TODO src`')), ('words in a code block', card('ファイル a がある', '```\ngrep -rn TODO src\n```')), ('gate leaves files', card('test ! -e broken', 'touch out')), ('gate of two checks', card('test ! -e broken', 'true && test ! -e broken'))]:
    first, lint = case(changes=changes); expect(name, first[0] == 0 and lint[0] == 0)
for name, after in [('finished', '[x] I-01 | a | run: 7'), ('skipped', '[-] I-01 | a | run: 7')]:
    first, lint = case(after=line('[ ] I-01 | a | run: -', after)); expect(name, lint[0] == 2)
first, lint = case(changes={**card('requirements: R-01\n', 'requirements: R-01\nno-wrong: R-01（目で見る）\n'), 'wrong/I-01/R-01.patch': None}); expect('excused requirement', lint[0] == 0 and 'UNPROVEN: I-01 no-wrong' in lint[1])
with tempfile.TemporaryDirectory() as d:
    d = pathlib.Path(d).resolve(); shutil.copy(sys.argv[1], d / 'plan.py')
    for name, text in {**PLAN, 'judge.sh': CHECK + '\n', 'items.md': LINE.replace(CHECK, f'{d}/judge.sh') + '\n', 'base/x': '', 'tree/x': '', 'tree/a': 'good\n'}.items():
        (d / name).parent.mkdir(parents=True, exist_ok=True); (d / name).write_text(text)
    (d / 'judge.sh').chmod(0o755); expect('check script beside the plan', run(d, 'rehearse', 'I-01', d / 'base', d / 'tree')[0] == 0 and run(d, 'lint')[0] == 0)
    (d / 'judge.sh').chmod(0o644); expect('check script loses its mode', 'changed since' in run(d, 'lint')[1])
    (d / 'judge.sh').write_text('true\n'); (d / 'judge.sh').chmod(0o755); expect('check script replaced', 'changed since' in run(d, 'lint')[1])
    for name in ('tree/a', 'base/x'): (d / name).chmod(0o755)
    expect('mode outside paths', 'the work changes x, outside paths' in run(d, 'rehearse', 'I-01', d / 'base', d / 'tree')[1])
    (d / 'base/x').chmod(0o644); (d / 'tree/x').unlink(); (d / 'tree/x').symlink_to('a'); expect('link outside paths', 'the work changes x' in run(d, 'rehearse', 'I-01', d / 'base', d / 'tree')[1])
with tempfile.TemporaryDirectory() as d:
    d = pathlib.Path(d); shutil.copy(sys.argv[1], d / 'plan.py')
    second = CARD.replace('I-01', 'I-02').replace('patch -p1 -i patches/I-02.patch', 'cp files/b b').replace('R-01', 'R-02')
    rows = LINE + '\n' + LINE.replace('I-01', 'I-02').replace('needs: -', 'needs: I-01').replace('repo/a', 'repo/b').replace('/a"', '/b"') + '\n'
    for name, text in {**PLAN, 'README.md': README + '- R-02：b\n', 'items.md': rows, 'items/I-02.md': second, 'files/b': 'good\n', 'wrong/I-02/R-02.patch': WRONG.replace('/a', '/b'),
                       'none/x': '', 'one/x': '', 'one/a': 'good\n', 'two/x': '', 'two/a': 'good\n', 'two/b': 'good\n'}.items():
        (d / name).parent.mkdir(parents=True, exist_ok=True); (d / name).write_text(text)
    expect('item that waits for another', [run(d, 'rehearse', 'I-01', d / 'none', d / 'one')[0], run(d, 'rehearse', 'I-02', d / 'one', d / 'two')[0], run(d, 'lint')[0]] == [0, 0, 0])
    (d / 'files/b').write_text('bad\n'); expect('file named by the card changed', run(d, 'lint')[1] == 'I-02: changed since its rehearsal\n'); (d / 'files/b').write_text('good\n')
    (d / 'patches/I-01.patch').write_text(GOOD + '\n'); expect('needed item changed', run(d, 'lint')[1] == 'I-01: changed since its rehearsal\nI-02: changed since its rehearsal\n')
with tempfile.TemporaryDirectory() as d:
    d = pathlib.Path(d); shutil.copy(sys.argv[1], d / 'plan.py'); (d / 'items.md').write_text(LINE + '\n')
    expect('ready', run(d, 'ready')[1] == 'START: I-01\n'); expect('unknown prefix', run(d, 'lint', 'S9-')[0] == 2)
    (d / 'items.md').write_text(LINE.replace('run: -', 'run: dead') + '\n'); expect('stalled plan', run(d, 'ready')[1] == 'WAIT: I-01\n')
print(f'plan.py lint and rehearse: {count} cases, failed: {bad}'); sys.exit(bool(bad))
