---
system: cl-stack-pathlib
test-system: cl-stack-pathlib/tests
brief: ../lane-cl-stack-cmdline/docs/capabilities/pathlib.md
---

# Command lines: resolve-command-line (cl-stack-pathlib#103)

Implement in `cl-stack-pathlib`. The brief section "Command lines (0.17.0) — locked" is the specification.

- `resolve-command-line (string &key syntax directory (filesystem *filesystem*) (pathext :default))` → argv list. Words come from `process-protocol:command-line-words` (process-protocol 0.12.0, public API only: `command-line-word-text`, `-start`, `-end`, `-quoted-p`); the grammar, its default and its conditions are not reimplemented here.
- No second program lookup: the candidate test (PATHEXT names, `file-p`, `executable-p` on `local-filesystem`) is shared with `which` through one internal function. `which` keeps its behaviour and its tests.
- No new dependencies. The `process-protocol` floor is already 0.12.0 in the `.asd`. Bump the system `:version` to 0.17.0. The symbol is exported from `src/package.lisp`. Put the code next to `which` in `src/facade.lisp` (or a new `src/command-line.lisp` added to the `.asd`).

Contract: `tests/command-line-test.lisp`. Existing tests stay green. Run with `cl-repo test --system cl-stack-pathlib` from the repo root.
