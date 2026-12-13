import importlib.machinery
import importlib.util
import json
import os
import subprocess
import tempfile
import time
from pathlib import Path

binary = os.environ['PROSE_LINT']
loader = importlib.machinery.SourceFileLoader('prose_lint', os.environ['PROSE_LINT_SRC'])
lint = importlib.util.module_from_spec(importlib.util.spec_from_loader('prose_lint', loader))
loader.exec_module(lint)
checks = 0


def check(condition, message):
    global checks
    checks += 1
    assert condition, message


def run(*args, stdin=None):
    return subprocess.run([binary, *args], input=stdin, capture_output=True)


def names(text, rules=None, **options):
    return {r['name'] for _, r in lint.lint_text(text, rules, **options)}


# rule name -> (texts that must hit, texts that must not hit)
CASES = {
    'em-dash': (['It works — mostly.'], ['Pages 3–5 cover it.', 'Use `a — b` literally.']),
    'arrow-chain': (['A → B → C → D'], ['A → B', 'A -> B -> C -> D']),
    'work-symbol': (['T-11 を先に直す', 'See E4 for details'], ['UTF-8 と SHA-256 を使う', 'HTTP/2 only']),
    'fullwidth-colon-end': (['見出し：', '結果：  '], ['比率は 3：2 です', 'Result: ok']),
    'ja-deixis': (['先ほどの結果を使う', '上記の手順で進める'], ['この手順で進める']),
    'ja-intensifier': (['非常に高い'], ['負荷は 21 です']),
    'ja-fukabori': (['深掘りした', '深掘りする'], ['原因を調べた']),
    'ja-damatte': (['エラーを黙って通す'], ['エラーを握りつぶさず報告する']),
    'ja-tsubusu': (['候補を潰した', '穴を潰す'], ['候補を除外した']),
    'ja-kiku': (['switch が効いた', '最適化が効いて速くなる', '一番効く'], ['効果を測る', '有効な値', '効き目を確かめる']),
    'ja-kowareru': (['設計が壊れる', '境界が壊れた'], ['ディスクが壊れる', '「壊れる」という語を避ける']),
    'ja-matomeruto': (['まとめると、直した'], ['要約を書く']),
    'ja-announce': (['この関数について説明します'], ['この関数は 3 つの値を返す']),
    'ja-hedge': (['改善したと言えるでしょう'], ['改善した']),
    'ja-contrast': (['原因はキャッシュではなく、設定の誤りです。'], ['キャッシュではなく設定を直す']),
    'en-intensifier': (['A robust parser', 'Seamlessly integrated'], ['The parser is robustly tested by 3 cases']),
    'en-hedge-adverb': (['This significantly helps', 'It is essentially done'], ['The difference is statistically significant']),
    'en-announce': (['In summary, it works.', 'Great question.'], ['The summary section is below.']),
    'emoji': (['完了しました 😊', 'Done ✅', 'Careful ⚠'], ['★ 判断メモ ─────', 'A → B', 'Use `😊` literally']),
    'en-contrast': (['It is not only fast but also small.'], ['It is fast and small.']),
}
names_in_source = {r['name'] for r in lint.RULES}
check(names_in_source == set(CASES), f'rules without cases: {names_in_source ^ set(CASES)}')


def run_cases(rules=None, **options):
    """Return the list of failed expectations."""
    failed = []
    for name, (positive, negative) in CASES.items():
        failed += [(name, 'miss', t) for t in positive if name not in names(t, rules, **options)]
        failed += [(name, 'false hit', t) for t in negative if name in names(t, rules, **options)]
    return failed


check(run_cases() == [], run_cases())

# English rules stay off Japanese lines and Japanese rules stay off English lines.
# Mixed lines: English rules hit English words and Japanese rules hit Japanese words on the same line.
check(names('robust な実装') == {'en-intensifier'}, names('robust な実装'))
check(names('robustな実装 を seamless に') == {'en-intensifier'}, 'English word next to Japanese text')
check(names('非常に robust な実装') == {'ja-intensifier', 'en-intensifier'}, 'both languages on one line')
check(names('T-11を直す') == {'work-symbol'}, 'work symbol next to Japanese text')
check(names('robustness を測る') == set() and names('設計が robustly 動く') == set(), 'English word edges')
check(names('実装 `robust` を確認') == set(), 'code span on a mixed line')
check(names('結果：') == {'fullwidth-colon-end'}, 'kana-less Japanese line')

# Mutants: dropping one rule must fail the cases, as must dropping each skip condition.
for rule in lint.RULES:
    failed = run_cases([r for r in lint.RULES if r is not rule])
    check(any(f[0] == rule['name'] for f in failed), f"cases do not depend on {rule['name']}")
check(run_cases(skip_code=False) != [], 'cases do not depend on code skipping')
check(names('> It works — mostly.') == set() and 'em-dash' in names('> It works — mostly.', skip_quote=False),
      'quote skipping is not exercised')
check(names('```\n— x\n```\ntext') == set() and 'em-dash' in names('```\n— x\n```\n— y'), 'fence handling')
check(names('~~~\n— x\n```\n— still code\n~~~\n') == set(), 'fence closes only on the same marker')
check(names('``a ` — b``') == set(), 'double-backtick inline code')

# Command line.
clean = run(stdin=b'Plain text.\n')
check(clean.returncode == 0 and clean.stdout == b'', clean)
dirty = run(stdin='1行目\n非常に高い\n'.encode())
check(dirty.returncode == 1 and dirty.stdout.decode().splitlines() == [
    '2\tja-intensifier\tdeny\tMaxim of Quality'], dirty)
dirty = run(stdin='a — b\nT-11\n'.encode())
check(dirty.stdout.decode().splitlines() == [
    '1\tem-dash\tdeny\tUser preference (no em dash)', '2\twork-symbol\twarn\tCurse of knowledge'], dirty)
with tempfile.TemporaryDirectory() as tmp:
    root = Path(tmp)
    (root / 'a.md').write_text('a — b\n')
    (root / 'bad.bin').write_bytes(b'\xff\xfe\x00bad')
    check(run(str(root / 'a.md')).returncode == 1, 'file input')
    check(run(str(root / 'missing.md')).returncode == 2, 'missing file')
    check(run(str(root / 'bad.bin')).returncode == 2, 'invalid utf-8')
    check(run('--no-such-option').returncode == 2, 'unknown option')
    listing = run('--list-rules')
    check(listing.returncode == 0 and len(listing.stdout.decode().splitlines()) == len(lint.RULES), listing)
    big = '\n'.join(['This line is clean and ordinary prose for the timing check.', '設計が壊れる — 非常に', 'T-11 → a → b → c'] * 1500)[:100_000]
    (root / 'big.md').write_text(big)
    start = time.time()
    result = run(str(root / 'big.md'))
    elapsed = time.time() - start
    check(len(big.encode()) >= 100_000 and result.returncode == 1 and elapsed < 1.0, f'100 KB took {elapsed:.2f}s')

    # Corpus mode over fixed transcript fragments.
    claude = root / 'claude' / 'proj'
    (claude / 's1' / 'subagents').mkdir(parents=True)
    codex = root / 'codex' / '2026' / '12' / '01'
    codex.mkdir(parents=True)

    def jsonl(path, rows):
        path.write_text(''.join(json.dumps(r, ensure_ascii=False) + '\n' for r in rows))

    def a(ts, text, model='claude-x', **extra):
        return dict(type='assistant', timestamp=ts, message=dict(model=model, content=[dict(type='text', text=text)]), **extra)

    def u(ts, text, **extra):
        return dict(type='user', timestamp=ts, origin=dict(kind='human'), message=dict(role='user', content=text), **extra)

    jsonl(claude / 's2.jsonl', [
        u('2026-12-01T13:00:00Z', 'first'), u('2026-12-01T13:01:00Z', 'second'), u('2026-12-01T13:02:00Z', 'third')])
    jsonl(claude / 's1.jsonl', [
        u('2026-12-01T10:00:00Z', 'やってください'),
        a('2026-12-01T10:01:00Z', 'a — b — c'),
        dict(type='assistant', timestamp='2026-12-01T10:01:30Z', message=dict(model='claude-x', content=[
            dict(type='tool_use', name='Skill', input=dict(skill='review')),
            dict(type='tool_use', name='Skill', input=dict(skill='review')), dict(type='tool_use', name='Bash', input={})])),
        u('2026-12-01T10:02:00Z', 'もう一度やり直して'),
        u('2026-12-01T10:02:20Z', 'もう一度お願いします'),
        u('2026-12-01T10:02:30Z', '<system-reminder>やり直し</system-reminder>'),
        u('2026-12-01T10:02:40Z', '<pasted_content id="x">やり直し もう一度</pasted_content>'),
        dict(type='user', timestamp='2026-12-01T10:02:50Z', origin=dict(kind='hook'), message=dict(content='もう一度')),
        dict(type='system', subtype='compact_boundary', timestamp='2026-12-01T10:03:00Z'),
        a('2026-12-01T10:04:00Z', '設計が壊れる。非常に高い。'),
        a('2026-12-09T10:00:00Z', 'clean text here'),
    ])
    jsonl(claude / 's1' / 'subagents' / 'agent-1.jsonl', [a('2026-12-01T11:00:00Z', 'x — y', isSidechain=True)])
    jsonl(codex / 'rollout-1.jsonl', [
        dict(type='session_meta', timestamp='2026-12-01T12:00:00Z', payload=dict(parent_thread_id='p')),
        dict(type='turn_context', timestamp='2026-12-01T12:00:01Z', payload=dict(model='gpt-x')),
        dict(type='response_item', timestamp='2026-12-01T12:00:02Z', payload=dict(type='message', role='user', content=[
            dict(type='input_text', text='# AGENTS.md instructions for /x')])),
        dict(type='response_item', timestamp='2026-12-01T12:00:03Z', payload=dict(type='message', role='user', content=[
            dict(type='input_text', text='違う、直して')])),
        dict(type='response_item', timestamp='2026-12-01T12:00:04Z', payload=dict(type='message', role='assistant', content=[
            dict(type='output_text', text='ok — fine')])),
        dict(type='compacted', timestamp='2026-12-01T12:00:05Z', payload=dict(message='')),
    ])
    result = run('--corpus', '--claude-dir', str(root / 'claude'), '--codex-dir', str(root / 'codex'))
    check(result.returncode == 0, result.stderr)
    out = json.loads(result.stdout)
    check(out['prose'] == [
        dict(week='2026-W49', cli='claude', agent='main', lang='en', model='claude-x', compaction='before',
             chars=9, hits=1, hits_per_1k=round(1000 / 9, 3), rules={'em-dash': 1}),
        dict(week='2026-W49', cli='claude', agent='main', lang='ja', model='claude-x', compaction='after',
             chars=13, hits=2, hits_per_1k=round(1000 * 2 / 13, 3), rules={'ja-intensifier': 1, 'ja-kowareru': 1}),
        dict(week='2026-W49', cli='claude', agent='sub', lang='en', model='claude-x', compaction='before',
             chars=5, hits=1, hits_per_1k=200.0, rules={'em-dash': 1}),
        dict(week='2026-W49', cli='codex', agent='sub', lang='en', model='gpt-x', compaction='before',
             chars=9, hits=1, hits_per_1k=round(1000 / 9, 3), rules={'em-dash': 1}),
        dict(week='2026-W50', cli='claude', agent='main', lang='en', model='claude-x', compaction='after',
             chars=15, hits=0, hits_per_1k=0.0, rules={}),
    ], json.dumps(out['prose'], ensure_ascii=False, indent=1))
    check(out['rework'] == [
        dict(week='2026-W49', cli='claude', agent='main', sessions=2, rework=1, rate=0.5),
        dict(week='2026-W49', cli='codex', agent='sub', sessions=1, rework=1, rate=1.0),
    ], out['rework'])
    check(out['skills'] == [dict(week='2026-W49', cli='claude', agent='main', skill='review', count=2)], out['skills'])
    check(out['compactions'] == [dict(week='2026-W49', cli='claude', agent='main', count=1),
                                 dict(week='2026-W49', cli='codex', agent='sub', count=1)], out['compactions'])
    # A session spanning two weeks is counted once, in the week of its first human prompt.
    jsonl(claude / 's3.jsonl', [u('2026-12-06T10:00:00Z', 'start'), u('2026-12-08T10:00:00Z', 'もう一度')])
    spanning = json.loads(run('--corpus', '--claude-dir', str(root / 'claude'), '--codex-dir', str(root / 'codex')).stdout)
    check(spanning['rework'][0] == dict(week='2026-W49', cli='claude', agent='main', sessions=3, rework=2, rate=0.667)
          and all(r['week'] != '2026-W50' for r in spanning['rework']), spanning['rework'])
    (claude / 's3.jsonl').unlink()
    windowed = json.loads(run('--corpus', '--claude-dir', str(root / 'claude'), '--codex-dir', str(root / 'codex'),
                              '--since', '2026-12-09').stdout)
    check([r['week'] for r in windowed['prose']] == ['2026-W50'] and windowed['rework'] == [], windowed)

print(f'{checks} prose-lint assertions passed')
