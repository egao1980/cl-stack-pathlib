# File locks and mapped files (#52, #142) — contract

[cl-stack-pathlib#52](https://github.com/egao1980/cl-stack-pathlib/issues/52). Python `fcntl.flock` / `msvcrt.locking` / `mmap`, Java `FileChannel.lock` / `FileChannel.map`, Node has neither built in. When this ships, the section moves to cl-stack `docs/capabilities/pathlib.md`.

## Decisions (locked)

| Decision | Choice |
|----------|--------|
| **Lock kind** | Advisory, whole-file, in one of two **families** the caller picks (see [Lock families](#lock-families-142)): `:flock` (the full level, default) and `:record` (the weaker level). `:flock` on POSIX: `flock(2)` on an fd the lock owns; SBCL / CCL: their FFI; ECL: `si:call-cfun` (as cl-repository's `roswell/fasl-lock.lisp`); ABCL: `flock(2)` through CFFI. Windows (both families): `LockFileEx` on a `CreateFileW` handle, whole range, zeroed OVERLAPPED. |
| **Per lock, not per process** | Each `lock-file` gets a lock of its own. Two locks on one file inside one image exclude each other exactly as two processes do, in both families. Not reentrant. |
| **The file** | `lock-file` creates the file when missing (empty, mode 0666 minus umask), never truncates or writes it. A directory signals `path-error`. |
| **Timeout** | `:timeout` NIL waits forever; 0 tries once; a positive real is seconds (poll with `LOCK_NB` / `LOCKFILE_FAIL_IMMEDIATELY`, at most 50 ms between tries). Expiry signals `file-lock-timeout`. |
| **Release** | `unlock-file` releases and closes; idempotent (→ T the first time, NIL after). `with-file-lock` releases on any exit. A lock left open is released when its fd closes (process exit). |
| **Backends** | Generics `fs-lock-file` / `fs-unlock-file` / `fs-lock-families`. Local: the OS lock. Memory: an in-image lock table with the same semantics (shared/exclusive, timeout), both families. Zip and any backend without a method: `unsupported-operation`. |
| **Mapping** | `map-file` returns a `buffer-protocol` `:foreign` buffer of `:u8` over the mapped bytes (`buffer-protocol:wrap-foreign` with a RELEASE that unmaps). `buffer-protocol:release` (or `unmap-file`) unmaps. |
| **Mapping access** | `:read` (PROT_READ, MAP_SHARED; the buffer is read-only) or `:write` (PROT_READ\|PROT_WRITE, MAP_SHARED). Windows: `CreateFileMappingW` + `MapViewOfFile`. |
| **Mapping range** | OFFSET (default 0) and LENGTH (default: file size − OFFSET). The range must lie inside the file: a mapping never grows a file. OFFSET need not be page aligned (the backend maps from the page below and offsets the buffer). |
| **Empty range** | LENGTH 0 (an empty file included) gives an empty buffer without calling mmap. |
| **Sync** | `sync-mapped-file` = `msync(MS_SYNC)` / `FlushViewOfFile` + `FlushFileBuffers`. After it returns, `read-bytes` of the file sees the writes. |
| **Mapping backends** | Generic `fs-map-file`. Local only; memory and zip: `unsupported-operation`. |
| **Dependencies** | `buffer-protocol` (first-party, already in the lock through other deps) joins `:depends-on`. CFFI only where the Lisp has no FFI of its own. |

## Surface

```lisp
;; locks
(lock-file designator &key (mode :exclusive) timeout (family :flock))   ; → FILE-LOCK
(unlock-file lock)                                      ; → T, or NIL when already released
(with-file-lock (var designator &key (mode :exclusive) timeout (family :flock)) &body body)   ; as WITH-OPEN-FILE
(file-lock-p x)
(file-lock-path lock)        ; the PATH locked
(file-lock-mode lock)        ; :SHARED or :EXCLUSIVE
(file-lock-held-p lock)      ; T until released
(file-lock-family lock)      ; :FLOCK or :RECORD (#142)
(file-lock-families &optional (filesystem *filesystem*))   ; the families FILESYSTEM can take now (#142)

(define-condition file-lock-timeout (path-error)  ; slots: mode, timeout
  ...)
(file-lock-timeout-mode c) (file-lock-timeout-timeout c)

(define-condition file-lock-family-unavailable (unsupported-operation)  ; slots: family, available (#142)
  ...)
(file-lock-family-unavailable-family c) (file-lock-family-unavailable-available c)

;; backend generics
(fs-lock-file fs pathname mode timeout family)  ; → FILE-LOCK, or NIL when TIMEOUT expired
(fs-unlock-file fs lock)                 ; → T / NIL
(fs-lock-families fs)                    ; → list of :FLOCK / :RECORD, possibly empty

;; mapped files
(map-file designator &key (access :read) (offset 0) length)  ; → buffer-protocol buffer
(unmap-file buffer)                                          ; = buffer-protocol:release
(sync-mapped-file buffer)                                    ; → buffer
(with-mapped-file (var designator &key (access :read) (offset 0) length) &body body)

(fs-map-file fs pathname access offset length)               ; → buffer
(fs-sync-mapped-file fs buffer)
```

## Semantics

- `mode`: `:shared` or `:exclusive`, else `type-error`. `timeout`: NIL or a non-negative real, else `type-error`.
- Shared locks coexist; an exclusive lock excludes every other lock on the file.
- `lock-file` signals `file-lock-timeout` (path, mode, timeout) when `fs-lock-file` returns NIL. Restart `retry` (pathlib's exported restart name): wait again for the same TIMEOUT.
- `with-file-lock` binds VAR to the lock, runs BODY, releases on every exit, returns BODY's values.
- `map-file` on a missing file: `path-not-found`; on a directory: `path-error`; a range outside the file: `path-error` naming the range; `:access` other than `:read` / `:write`: `type-error`.
- Writing a `:read` mapping signals `buffer-protocol:buffer-read-only-error`.
- A `:write` mapping's changes reach the file; `sync-mapped-file` makes them visible to `read-bytes` at once.
- `unmap-file` / `release` twice: the second is a no-op on the mapping (buffer-protocol's released state answers).

## Contract (tests)

`tests/lock-mmap-test.lisp`:

- lock-file / unlock-file on local and memory: exclusive excludes exclusive and shared (`:timeout 0` → `file-lock-timeout` with its slots), shared + shared coexist, release lets the next lock in, `unlock-file` idempotent, the file is created and stays empty, a directory is refused, bad `mode` / `timeout` are `type-error`s.
- A positive timeout waits: a lock released from another thread after 0.2 s is taken under `:timeout 5`.
- `with-file-lock` releases on a non-local exit.
- the `retry` restart on `file-lock-timeout` waits again.
- zip: `lock-file` and `map-file` signal `unsupported-operation`.
- Two processes (POSIX, `python3` on PATH, else skipped): a child holding `fcntl.flock(LOCK_EX)` makes `lock-file :timeout 0` time out; after the child exits the lock is taken.
- map-file `:read`: bytes equal the file; OFFSET / LENGTH slice (unaligned offset); empty file → empty buffer; range past the end, a missing file, a directory are refused; writing a `:read` buffer signals `buffer-read-only-error`.
- map-file `:write`: set bytes, `sync-mapped-file`, `read-bytes` shows them; the file size is unchanged.
- memory: `map-file` signals `unsupported-operation`.

## Lock families (#142)

[cl-stack-pathlib#142](https://github.com/egao1980/cl-stack-pathlib/issues/142). POSIX has two advisory lock families: `flock(2)` locks and record locks (`fcntl(F_SETLK)`, which Python's `fcntl.lockf`, Java's `FileChannel#lock` and most databases take). Whether the two see each other depends on the OS. The user's decision (2026-12-24, comments on #142): two contract levels, both available on every Lisp, chosen by the caller.

### Decisions (locked)

| Decision | Choice |
|----------|--------|
| **Names** | Keyword `:family` on `lock-file` / `with-file-lock`. `:flock` = the **full level** (flock semantics, as SBCL / CCL / ECL had in 0.25.0). `:record` = the **weaker level** (POSIX record locks: what plain ABCL / the JVM gives). Anything else: `type-error`. |
| **Caller's choice, every Lisp** | Both families on SBCL, CCL, ECL and ABCL. The family is a property of the lock asked for, not of the Lisp. |
| **Default** | `:flock` on every Lisp, ABCL included (0.25.0's ABCL default was the record family through FileChannel: this changes). No special variable: a caller who wants `:record` says so. |
| **Which family is in force** | `(file-lock-family lock)` → the family of that lock. `(file-lock-families &optional fs)` → the families FS can take now, in the order `(:flock :record)` minus the missing ones; it calls generic `fs-lock-families`. Local: both on SBCL / CCL / ECL / Windows; ABCL: both when CFFI can call `flock`, else `(:record)`. Memory: both. Zip and any backend without a method: NIL. |
| **ABCL full level** | `flock(2)` through CFFI on an fd from `open(2)` through CFFI, which the lock owns. No secondary system and no feature: `cffi` is already in `:depends-on` on ABCL (for `map-file`), so the full level loads with `cl-stack-pathlib`. Its run-time condition is CFFI reaching libc (JNA on the classpath, as for `map-file`). |
| **ABCL weaker level** | `FileChannel#tryLock` (0.25.0's code), with the in-image table deciding between this image's locks. |
| **`:record` elsewhere (POSIX)** | `fcntl(F_SETLK)` with `F_RDLCK` / `F_WRLCK`, `l_whence SEEK_SET`, `l_start 0`, `l_len 0` (whole file), through each Lisp's FFI (ECL: `si:call-cfun`). Record locks belong to the process and drop when the process closes *any* fd of the file, so the image keeps **one fd per file** while it holds a record lock on it, and an in-image table (as on ABCL) decides between the image's own locks, keyed by file identity (0.28.0); the OS lock is released when the last record lock of the image on that file is released. |
| **Windows** | Both families are `LockFileEx` (0.25.0's code); `file-lock-family` still answers the family asked for. The two families exclude each other. |
| **Families against each other** | Local: pathlib adds no exclusion between the families: within an image and across processes a `:flock` lock and a `:record` lock exclude each other exactly when the OS says so (table below). Memory: one in-image table for both families, so they exclude each other. |
| **Unavailable family** | `lock-file` checks FAMILY against `fs-lock-families` before calling `fs-lock-file`. Missing: signal `file-lock-family-unavailable` (an `unsupported-operation`; `operation` = `fs-lock-file`; slots `family` = the family asked for, `available` = `fs-lock-families`'s list; the path). Restart `use-value` (one argument, a family): lock with that family instead (checked again). `retry` from `with-path-restarts` stays as it is. |
| **Backend generic** | `fs-lock-file` gains a fifth required argument FAMILY (no compatibility shim; owners update their methods). `lock-file` passes it. |

### Families against each other, per OS

Measured with Python's `fcntl.flock` / `fcntl.lockf` on two processes and within one process.

| OS | `:flock` vs `:record` | Source |
|----|----------------------|--------|
| Linux (local filesystems) | **independent**: neither excludes the other | `flock(2)` NOTES: "no interaction between the types of lock placed by flock() and fcntl(2)" (since Linux 2.0). NFS/CIFS emulate flock with byte-range locks: not covered. |
| macOS (Darwin 27, APFS) | **exclude each other**, across processes and within one process | measured 2026-12-24 (holder/taker in all four combinations, and in one process) |
| Windows | **exclude each other** | both are `LockFileEx` |
| other (BSDs, …) | not stated; tests skip the cross-family checks | — |

### Which tests belong to which level

`tests/lock-family-test.lisp` (and the existing `tests/lock-mmap-test.lisp`, which runs at the default `:flock`):

- **Both levels, every backend** (local, memory): `:family` validated (`type-error`), default family `:flock`, `file-lock-family` answers, `with-file-lock` passes `:family`; the in-image contract of `lock-mmap-test` (exclusive excludes exclusive and shared, shared coexist, release lets the next in, idempotent unlock, timeout waits for a release from another thread, `retry`) holds for `:record` too.
- **Reporting**: `file-lock-families` → `(:flock :record)` on local and memory, NIL on zip.
- **Unavailable family**: a local filesystem subclass whose `fs-lock-families` answers `(:record)`: `:flock` signals `file-lock-family-unavailable` (family, available, a `unsupported-operation`), `use-value :record` gives a `:record` lock.
- **Full level, cross-process** (POSIX + `python3`): a `fcntl.flock` holder excludes `:flock`; a `:flock` holder excludes a `fcntl.flock` taker. (`lock-mmap-test`'s `file-lock-across-processes` too.)
- **Weaker level, cross-process** (POSIX + `python3`): a `fcntl.lockf` holder excludes `:record`; a `:record` holder excludes a `fcntl.lockf` taker.
- **Weaker level keeps its OS lock**: two shared `:record` locks in one image, one released: a `lockf` taker in a child is still excluded; both released: it gets in.
- **Across families** (per the OS table; skipped elsewhere): child `flock` holder vs `:record`, child `lockf` holder vs `:flock`, both directions, and `:flock` vs `:record` in one image.

### How the tests run on ABCL

- `cl-repo test --lisp abcl-bin/1.9.3` (or `CL_REPOSITORY_LISP=abcl-bin/1.9.3 cl-repo test`) runs them on ABCL locally; CI's `test-abcl` leg does the same on Linux.
- The team-solve verdict is `check-feature.sh`, which runs `cl-repo test --system cl-stack-pathlib`; `cl-repo test` takes its Lisp from `CL_REPOSITORY_LISP` when `--lisp` is absent, so `CL_REPOSITORY_LISP=abcl-bin/1.9.3 bash check-feature.sh` is the ABCL verdict. Run it once per Lisp (SBCL default, then ABCL). A full ABCL run takes about 12 minutes on the Mac, about 20 on CI.
- Since 0.25.2 (#141) the test-op fails a run that finds no tests, so an ABCL run that silently skips the suite cannot pass.
- `file-lock-across-processes` is skipped on ABCL on Linux until this work lands (#147 added the skip); remove it here.
