"""Record the modes Python gives a fresh file under several umasks.

Usage (from the repo root, POSIX):
  uv run python -I tests/fixtures/gen-umask-modes.py > tests/fixtures/umask-modes.sexp

Per umask: tempfile.mkstemp's mode, then (MODE . RESULT) for
os.open(O_CREAT|O_EXCL|O_WRONLY, MODE).
"""
import os, stat, tempfile, shutil

UMASKS = (0o022, 0o077, 0o027, 0o002)
MODES = (0o600, 0o644, 0o755, 0o666, 0o777, 0o640)
d = tempfile.mkdtemp()
rows = []
try:
    for um in UMASKS:
        old = os.umask(um)
        try:
            fd, p = tempfile.mkstemp(dir=d); os.close(fd)
            mk = stat.S_IMODE(os.stat(p).st_mode); os.unlink(p)
            pairs = []
            for m in MODES:
                p = os.path.join(d, "f")
                fd = os.open(p, os.O_CREAT | os.O_EXCL | os.O_WRONLY, m); os.close(fd)
                pairs.append((m, stat.S_IMODE(os.stat(p).st_mode))); os.unlink(p)
        finally:
            os.umask(old)
        rows.append((um, mk, pairs))
finally:
    shutil.rmtree(d)
print(";; (umask mkstemp-mode ((mode . os.open-mode) ...)), octal. gen-umask-modes.py")
for um, mk, pairs in rows:
    print("(#o%o #o%o (%s))" % (um, mk, " ".join("(#o%o . #o%o)" % pr for pr in pairs)))
