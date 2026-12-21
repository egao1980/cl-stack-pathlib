---
system: cl-stack-pathlib
test-system: cl-stack-pathlib/tests
---

# Slice: `:check` on write-*-beneath (egao1980/cl-stack-pathlib#109)

Needed by egao1980/agent-tools#29: a permission check on the resolved target
must run inside the walk, so a link swapped after the check cannot redirect the
write to another file in the root.

## API

- `write-bytes-beneath (root relative bytes &key expected-hash mode check)`
- `write-text-beneath (root relative text &key expected-hash mode check)` passes
  `:check` through.
- Generic `fs-write-atomic-beneath (fs root relative bytes &key expected-hash mode check)`;
  every method takes and honours `:check`: the logical walk / memory method in
  `src/beneath.lisp` and the race-free SBCL unix method in `src/local-beneath.lisp`.

## Locked decisions

- Keyword name: `:check`. Default `NIL` = today's behaviour exactly.
- Otherwise a function of one argument: the root-relative resolved string, the
  same string the call returns as its RESOLVED value (`"a.txt"`, `"sub/b.txt"`,
  after links: `in-file` -> `"a.txt"`).
- Called exactly once per write, after the walk has fixed the target (links
  followed) and BEFORE anything is created or written, including missing parent
  directories the write would otherwise make. A walk that signals (path-escape,
  etc.) signals before the check is called.
- Returns normally: the write proceeds as today. Its value is ignored (NIL, T or
  anything else all proceed).
- Exits non-locally (error that propagates, THROW, RETURN-FROM): the tree is
  unchanged: no file, no temp file, no new directory, old content intact. The
  check's own condition propagates unchanged.
- `:expected-hash` (CAS, CONTENT-HASH-MISMATCH and its restarts) and `:mode`
  behaviour are unchanged; the check still runs before the write.
- Every backend (local race-free walk, local logical walk, memory).
- Docstrings of the three operators updated; README gets a 0.18.0 line;
  `cl-stack-pathlib.asd` version 0.18.0.

## Contract tests

`tests/beneath-check-test.lisp` (all parametrized over `:local` / `:memory`).
