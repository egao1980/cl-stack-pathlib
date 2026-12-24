---
system: cl-stack-pathlib
test-system: cl-stack-pathlib/tests
brief: docs/brief-locks-mmap.md
---

# cl-stack-pathlib#52: file locks and memory-mapped files

Implement the surface in `docs/brief-locks-mmap.md` (locked decisions, surface, semantics) so that `tests/lock-mmap-test.lisp` passes and every existing test stays green.

- Locks: `lock-file`, `unlock-file`, `with-file-lock`, `file-lock-p`, `file-lock-path`, `file-lock-mode`, `file-lock-held-p`, condition `file-lock-timeout` (a `path-error`, readers `file-lock-timeout-mode` / `file-lock-timeout-timeout`, restart `retry`), generics `fs-lock-file` / `fs-unlock-file`. Local backend: flock(2) per lock fd (LockFileEx on Windows, FileChannel on ABCL, ECL through si:call-cfun as in cl-repository `roswell/fasl-lock.lisp`). Memory backend: in-image lock table. Zip: unsupported-operation.
- Mapped files: `map-file`, `unmap-file`, `sync-mapped-file`, `with-mapped-file`, generics `fs-map-file` / `fs-sync-mapped-file`, returning a `buffer-protocol` `:foreign` `:u8` buffer (`buffer-protocol:wrap-foreign` with an unmapping RELEASE). Local only.
- Add `buffer-protocol` to the main system's `:depends-on`; export every new symbol; minor version bump (0.25.0) and a README note.
- Public interface only: no `pkg::internal` of other systems.
