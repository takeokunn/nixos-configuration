import os
import re
import stat
import subprocess
import tempfile
from pathlib import Path

from PIL import Image

binary = os.environ['PR_SHOT_BOX']
checks = 0
HALF = 3  # independent oracle: a 6 px stroke drawn without antialiasing covers 7 px around the center line


def check(condition, message):
    global checks
    checks += 1
    assert condition, message


def run(exe, *args):
    return subprocess.run([exe, *args], text=True, capture_output=True)


def make_source(path, size=(1440, 900)):
    image = Image.new('RGB', size)
    image.putdata([((x * 7) % 251, (y * 3) % 241, (x + y) % 239) for y in range(size[1]) for x in range(size[0])])
    image.save(path)
    return image


def on_band(x, y, rect):
    x1, y1, x2, y2 = rect
    outer = x1 - HALF <= x <= x2 + HALF and y1 - HALF <= y <= y2 + HALF
    inner = x1 + HALF < x < x2 - HALF and y1 + HALF < y < y2 - HALF
    return outer and not inner


def pixel_problems(source, drawn, rects):
    if drawn.size != source.size:
        return ['size']
    problems = []
    for y in range(source.size[1]):
        for x in range(source.size[0]):
            red = any(on_band(x, y, r) for r in rects)
            want = (255, 0, 0) if red else source.getpixel((x, y))
            if drawn.getpixel((x, y))[:3] != want:
                problems.append((x, y))
                if len(problems) > 3:
                    return problems
    return problems


def good_case(exe, root):
    """Return problems found when drawing two overlapping rectangles; empty means correct."""
    src = root / 'src.png'
    out = root / 'out.png'
    out.unlink(missing_ok=True)
    source = make_source(src)
    rects = [(100, 200, 500, 400), (300, 300, 700, 600)]
    result = run(exe, str(src), '--rect', '100,200,500,400', '--rect', '300,300,700,600', '-o', str(out))
    if result.returncode != 0 or not out.exists():
        return [('exit', result.returncode, result.stderr)]
    return pixel_problems(source, Image.open(out).convert('RGB'), rects)


with tempfile.TemporaryDirectory() as tmp:
    root = Path(tmp)
    check(good_case(binary, root) == [], good_case(binary, root))

    src, out = root / 'src.png', root / 'out.png'
    source = make_source(src, (200, 120))
    result = run(binary, str(src), '--rect', '10,10,190,110', '-o', str(out))
    check(result.returncode == 0 and Image.open(out).size == (200, 120), result)

    # Frames that leave the image exit with 2 and leave no output.
    for rect in ['2,10,100,100', '10,2,100,100', '10,10,197,100', '10,10,100,117']:
        out.unlink(missing_ok=True)
        result = run(binary, str(src), '--rect', rect, '-o', str(out))
        check(result.returncode == 2 and not out.exists(), (rect, result))
    # The tightest frame that still fits.
    result = run(binary, str(src), '--rect', '3,3,196,116', '-o', str(out))
    check(result.returncode == 0, result)
    out.unlink()
    result = run(binary, str(src), '--rect', '10,10,100,100', '--rect', '10,10,300,100', '-o', str(out))
    check(result.returncode == 2 and not out.exists(), 'one overflowing rectangle among valid ones')

    for args in (['--rect', '50,10,50,100'], ['--rect', '60,10,50,100'], ['--rect', '10,10,100'], ['--rect', 'a,b,c,d'], []):
        result = run(binary, str(src), *args, '-o', str(out))
        check(result.returncode == 2 and not out.exists(), (args, result))
    check(run(binary, str(root / 'missing.png'), '--rect', '10,10,100,100', '-o', str(out)).returncode == 2, 'missing input')
    (root / 'text.png').write_text('not an image')
    check(run(binary, str(root / 'text.png'), '--rect', '10,10,100,100', '-o', str(out)).returncode == 2, 'not an image')
    source.convert('RGB').save(root / 'photo.jpg')
    check(run(binary, str(root / 'photo.jpg'), '--rect', '10,10,100,100', '-o', str(out)).returncode == 2, 'jpeg input')
    check(run(binary, str(src), '--rect', '10,10,100,100').returncode == 2, 'missing -o')

    # Every failure path leaves nothing in the output directory.
    text = Path(binary).read_text()
    broken = {
        'magick exits non-zero': re.sub(r"(?m)^MAGICK = .*$", "MAGICK = '/usr/bin/false'", text),
        'magick is missing': re.sub(r"(?m)^MAGICK = .*$", "MAGICK = '/nonexistent/magick'", text),
        'verification fails': text.replace("COLOR = '#FF0000'", "COLOR = '#FE0000'"),
    }
    for label, body in broken.items():
        check(body != text, label)
        exe = root / 'broken'
        exe.write_text(body)
        exe.chmod(exe.stat().st_mode | stat.S_IXUSR)
        target = root / 'empty'
        target.mkdir()
        result = run(str(exe), str(src), '--rect', '10,10,100,100', '-o', str(target / 'out.png'))
        check(result.returncode == 1 and os.listdir(target) == [], (label, result, os.listdir(target)))
        target.rmdir()
    result = run(binary, str(src), '--rect', '10,10,100,100', '-o', str(root / 'no-dir' / 'out.png'))
    check(result.returncode == 2, 'missing output directory')
    result = run(binary, str(src), '--rect', '10,10,100,100', '-o', str(out))
    check(result.returncode == 0 and os.listdir(root).count('out.png') == 1
          and not [f for f in os.listdir(root) if f.startswith('tmp')], 'success leaves only the output')
    # A new output follows the umask; an existing output keeps its mode.
    def run_umask022(*args):
        return subprocess.run([binary, *args], text=True, capture_output=True, preexec_fn=lambda: os.umask(0o022))

    fresh = root / 'fresh.png'
    check(run_umask022(str(src), '--rect', '10,10,100,100', '-o', str(fresh)).returncode == 0, 'fresh output')
    check(fresh.stat().st_mode & 0o777 == 0o644, oct(fresh.stat().st_mode & 0o777))
    private = root / 'private.png'
    private.write_bytes(b'old')
    private.chmod(0o600)
    check(run_umask022(str(src), '--rect', '10,10,100,100', '-o', str(private)).returncode == 0, 'overwrite')
    check(private.stat().st_mode & 0o777 == 0o600 and Image.open(private).size == (200, 120),
          oct(private.stat().st_mode & 0o777))

    # Mutants: breaking the drawing must fail the good case.
    for old, new in [("COLOR = '#FF0000'", "COLOR = '#FE0000'"), ('WIDTH = 6', 'WIDTH = 0'), ('WIDTH = 6', 'WIDTH = 4'),
                     ('RED = (255, 0, 0, 255)', 'RED = (254, 0, 0, 255)'), ("'+antialias', ", '')]:
        check(old in text, f'mutation target missing: {old}')
        mutant = root / 'mutant'
        mutant.write_text(text.replace(old, new, 1))
        mutant.chmod(mutant.stat().st_mode | stat.S_IXUSR)
        check(good_case(str(mutant), root) != [], f'tests do not notice: {old} -> {new}')

print(f'{checks} pr-shot-box assertions passed')
