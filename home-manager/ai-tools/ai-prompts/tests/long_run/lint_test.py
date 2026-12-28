"""plan.py lint accepts a complete card and rejects each defect; plan.py ready names what holds up a stalled plan."""
import pathlib, shutil, subprocess, sys, tempfile
CARD = """# I-01：例

model: cheap

## 目的

ファイル a がある。

## 触るファイル

a

## 前提

`test ! -e a` が exit 0。

## 手順

1. `touch a`

## 判定

`test -e a` が exit 0。

## つまずいたとき

どれにも当たらない：出力をそのまま進行役に返す
"""
LINE = '- [ ] I-01 | a | run: - | needs: - | after: - | paths: a | check: test -e a'
def run(command, line=LINE, card=CARD):
    with tempfile.TemporaryDirectory() as d:
        d = pathlib.Path(d); shutil.copy(sys.argv[1], d / 'plan.py'); (d / 'items.md').write_text(line + '\n'); (d / 'items').mkdir()
        if card is not None: (d / 'items' / 'I-01.md').write_text(card)
        r = subprocess.run([sys.executable, '-I', d / 'plan.py', command], capture_output=True, text=True); return r.returncode, r.stdout
bad = [x for x, card in [('missing card', None), ('no model', CARD.replace('model: cheap\n', '')), ('no steps', CARD.replace('1. `touch a`', '')),
       ('unnumbered', CARD.replace('1. `touch a`', '`touch a`')), ('no command', CARD.replace('`test -e a`', '確かめる')),
       ('placeholder', CARD.replace('ファイル a がある', '<結果を書く>')), ('vague', CARD.replace('ファイル a がある', '適宜直す')),
       ('no failures', CARD.split('## つまずいたとき')[0])] if run('lint', card=card)[0] != 1]
if run('lint')[0] != 0: bad.append('complete card rejected')
if run('lint', line=LINE.replace('paths: a', 'paths: -'))[0] != 1: bad.append('no paths')
if run('ready')[1] != 'START: I-01\n': bad.append('ready')
if run('ready', line=LINE.replace('run: -', 'run: dead'))[1] != 'WAIT: I-01\n': bad.append('stalled plan is silent')
print(f'plan.py lint: 12 cases, failed: {bad}'); sys.exit(bool(bad))
