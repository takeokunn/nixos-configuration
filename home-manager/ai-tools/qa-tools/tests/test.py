import json
import os
import subprocess
import tempfile
from pathlib import Path

findings = os.environ['FINDINGS']
mermaid = os.environ['MERMAID']
checks = 0
fixtures = 0

def check(condition, message):
    global checks
    checks += 1
    assert condition, message

def run(*args):
    return subprocess.run(args, text=True, capture_output=True)

def finding(id, severity='important', status='proven', disposition='new'):
    return dict(id=id, track='review', file='src/a', line=1, severity=severity,
                original_severity=severity, category='correctness', summary='Example',
                scenario='Example scenario', proof=dict(tier=4, command='test', output='failed', expected='passed'),
                refutation=dict(result='reproduced', reason='observed'), status=status, disposition=disposition)

with tempfile.TemporaryDirectory() as tmp:
    root = Path(tmp)
    def fixture(name, data):
        global fixtures
        fixtures += 1
        path = root / name
        path.write_text(data)
        return str(path)
    ledger = dict(format_version=1, repository='example/project', pr=1, head='head', base='base',
                  merge_base='merge', depth='review', stack=dict(base_branch='main', parent_pr=None), intent='intent', base_tip='tip', base_commits=[],
                  threads=[], tracks=[dict(name='review', executed=True, count=3)], probes=[],
                  findings=[finding('review/1'), finding('review/2', status='unproven'),
                            finding('review/3', status='refuted')])
    old = fixture('old.json', json.dumps(ledger))
    result = run(findings, 'counts', old)
    check(result.returncode == 0, result.stderr)
    check(json.loads(result.stdout) == dict(total=3, proven=1, unproven=1, refuted=1, pre_existing=0, resolved=0), result.stdout)
    result = run(findings, 'list', old)
    check(result.returncode == 0 and 'review/1' in result.stdout and 'review/3' in result.stdout, result.stdout)
    result = run(findings, 'render', old)
    check(result.returncode == 0 and all(x in result.stdout for x in ['Review findings', 'Unproven', 'Refuted', 'review/1', 'review/2', 'review/3']), result.stdout)
    bad = dict(ledger)
    del bad['head']
    badfile = fixture('missing.json', json.dumps(bad))
    result = run(findings, 'counts', badfile)
    check(result.returncode != 0 and 'invalid ledger' in result.stderr, result.stderr)
    bad = dict(ledger, findings=[finding('review/1', severity='unknown')])
    badfile = fixture('severity.json', json.dumps(bad))
    result = run(findings, 'counts', badfile)
    check(result.returncode != 0 and 'invalid ledger' in result.stderr, result.stderr)
    new = dict(ledger, findings=[finding('review/1', severity='critical'), finding('review/2', disposition='carried'), finding('review/4')])
    newfile = fixture('new.json', json.dumps(new))
    result = run(findings, 'diff', old, newfile)
    check(result.returncode == 0, result.stderr)
    for row in ['severity changed | review/1', 'carried | review/2', 'resolved | review/3', 'new | review/4']:
        check(row in result.stdout, result.stdout)
    valid = fixture('valid.md', '''```mermaid\nsequenceDiagram\n A->>B: hello\n```\n```mermaid\nflowchart LR\n A-->B\n classDef changed fill:#fff\n```\n```mermaid\nerDiagram\n A ||--o{ B : has\n```\n```mermaid\nstateDiagram-v2\n [*] --> Ready\n```\n''')
    result = run(mermaid, valid)
    check(result.returncode == 0 and '4 blocks, 0 NG' in result.stdout, result.stdout + result.stderr)
    invalid = fixture('invalid.md', '```mermaid\nflowchart LR\n A-->B\n```\n```mermaid\nflowchart LR\n A --> --> B\n```\n')
    result = run(mermaid, invalid)
    check(result.returncode == 1 and 'block 2: NG' in result.stdout, result.stdout + result.stderr)
    empty = fixture('empty.md', '# No diagrams\n')
    result = run(mermaid, empty)
    check(result.returncode == 0 and '0 blocks' in result.stdout, result.stdout + result.stderr)
    print(f'{fixtures} fixtures, {checks} assertions passed')
