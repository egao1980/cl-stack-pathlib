---
system: cl-stack-pathlib
test-system: cl-stack-pathlib/tests
brief: docs/brief-locks-mmap.md
---

# cl-stack-pathlib#142: lock families (full :flock, weaker :record) on every Lisp

Implement the "Lock families (#142)" section of `docs/brief-locks-mmap.md` (locked decisions, per-OS table) so that `tests/lock-family-test.lisp` passes and every existing test stays green, on SBCL and on ABCL.

- `lock-file` / `with-file-lock` gain `:family` (`:flock` default, `:record`); `type-error` otherwise. `fs-lock-file` gains a fifth required argument FAMILY; update every method (local POSIX, SBCL win32, ABCL, memory, the default).
- `file-lock-family` reader; `file-lock-families` (&optional filesystem, default `*filesystem*`) over a new generic `fs-lock-families`: local `(:flock :record)` (ABCL: `(:record)` when CFFI cannot call `flock`), memory both, default method NIL.
- Condition `file-lock-family-unavailable` (subclass of `unsupported-operation`, readers `file-lock-family-unavailable-family` / `-available`), signalled by `lock-file` before `fs-lock-file`; restart `use-value` (a family).
- POSIX `:record`: `fcntl(F_SETLK)` whole-file record locks, one fd per file per image while it holds record locks, an in-image table between the image's own locks (as ABCL's FileChannel code does today).
- ABCL `:flock`: `open(2)` + `flock(2)` through CFFI (cffi is already in `:depends-on` on ABCL). ABCL `:record`: the existing FileChannel code.
- Windows: both families are the existing `LockFileEx` code.
- Memory: one in-image table for both families.
- Remove the ABCL-on-Linux skip in `file-lock-across-processes` (tests/lock-mmap-test.lisp, added by #147): the default `:flock` must exclude a python flock holder there too.
- Export every new symbol; README section; minor version bump (0.26.0). ECL: implement where it is cheap (`si:call-cfun` for `fcntl`), but its CI leg is off and nothing waits for it.
- Public interface only: no `pkg::internal` of other systems.
- Verdict on both Lisps: `bash check-feature.sh` (SBCL), then `CL_REPOSITORY_LISP=abcl-bin/1.9.3 bash check-feature.sh` (ABCL).
