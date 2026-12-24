# File locks and mapped files (#52) — contract

[cl-stack-pathlib#52](https://github.com/egao1980/cl-stack-pathlib/issues/52). Python `fcntl.flock` / `msvcrt.locking` / `mmap`, Java `FileChannel.lock` / `FileChannel.map`, Node has neither built in. When this ships, the section moves to cl-stack `docs/capabilities/pathlib.md`.

## Decisions (locked)

| Decision | Choice |
|----------|--------|
| **Lock kind** | Advisory, whole-file. POSIX: `flock(2)` on an fd the lock owns. Windows: `LockFileEx` on a `CreateFileW` handle, whole range, zeroed OVERLAPPED. ABCL: `FileChannel#lock` / `tryLock`. ECL: `flock` through `si:call-cfun` (as cl-repository's `roswell/fasl-lock.lisp`). CCL / SBCL: their FFI. |
| **Per lock, not per process** | Each `lock-file` opens its own fd/handle. Two locks on one file inside one image exclude each other exactly as two processes do (flock semantics). Not reentrant. |
| **The file** | `lock-file` creates the file when missing (empty, mode 0666 minus umask), never truncates or writes it. A directory signals `path-error`. |
| **Timeout** | `:timeout` NIL waits forever; 0 tries once; a positive real is seconds (poll with `LOCK_NB` / `LOCKFILE_FAIL_IMMEDIATELY`, at most 50 ms between tries). Expiry signals `file-lock-timeout`. |
| **Release** | `unlock-file` releases and closes; idempotent (→ T the first time, NIL after). `with-file-lock` releases on any exit. A lock left open is released when its fd closes (process exit). |
| **Backends** | Generics `fs-lock-file` / `fs-unlock-file`. Local: the OS lock. Memory: an in-image lock table with the same semantics (shared/exclusive, timeout). Zip and any backend without a method: `unsupported-operation`. |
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
(lock-file designator &key (mode :exclusive) timeout)   ; → FILE-LOCK
(unlock-file lock)                                      ; → T, or NIL when already released
(with-file-lock (var designator &key (mode :exclusive) timeout) &body body)   ; as WITH-OPEN-FILE
(file-lock-p x)
(file-lock-path lock)        ; the PATH locked
(file-lock-mode lock)        ; :SHARED or :EXCLUSIVE
(file-lock-held-p lock)      ; T until released

(define-condition file-lock-timeout (path-error)  ; slots: mode, timeout
  ...)
(file-lock-timeout-mode c) (file-lock-timeout-timeout c)

;; backend generics
(fs-lock-file fs pathname mode timeout)  ; → FILE-LOCK, or NIL when TIMEOUT expired
(fs-unlock-file fs lock)                 ; → T / NIL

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
