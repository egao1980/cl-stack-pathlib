# cl-stack-pathlib

MIT. CLOS **path** values + pluggable **filesystem** protocol for [cl-stack](https://github.com/egao1980/cl-stack).

Python **pathlib** / Java **NIO.2 Path+Files+FileSystem** feature shape, Common Lisp DX:

- pathnames under the hood (UIOP)
- `path` objects bound to a `filesystem`
- keyword-heavy facade (`join`, `absolute` vs `resolve`, `read-text`, …)
- conditions + restarts (`create-parents`, `create-file`, `overwrite`, …)
- escape hatch: `path-pathname`

## Why

OCI install roots and generated `cl-repo-init` must keep path identity (`/tmp` ≠ `/private/tmp`). That is `absolute` (no symlink resolve), not `resolve` (NIO `toRealPath` / pathlib `resolve`).

Virtual FS support: specialize `filesystem` (shipped: `local-filesystem`, `memory-filesystem`, `zip-filesystem`). URI schemes: `file://`, `zip://` (RFC 8089 archive path + `!/` entry: `zip:///tmp/data.zip!/x`, `zip:///C:/app/data.zip!/x`).

## Quick start

```lisp
(asdf:load-system "cl-stack-pathlib")
(use-package :cl-stack-pathlib) ; or (:local-nicknames (#:sp #:cl-stack-pathlib))

(join "/opt/pkg" "native" "libssl.so")
(absolute "relative/x")          ; no symlink follow
(resolve "/etc/passwd")          ; real path

(with-filesystem ((make-memory-filesystem))
  (write-text "/a/b.txt" "hi")
  (read-text "/a/b.txt"))

(with-temp-directory (tmp)
  (write-text (join tmp "x.txt") "hi")
  (copytree tmp "/backup")
  (which "sbcl"))

;; recoveries (CL restarts)
(with-auto-create-parents
  (mkdir "/deep/nested" :parents nil))   ; CREATE-PARENTS + RETRY

(with-auto-create-file
  (read-bytes "/new.txt"))               ; CREATE-FILE (empty) + RETRY

;; zip:// — archive as a filesystem (read-only; stored + deflate)
(write-zip-file "/tmp/data.zip" '(("countries/DE.sexp" "(:code \"DE\")")))
(read-text "zip:///tmp/data.zip!/countries/DE.sexp")
(read-text "zip:///C:/app/data.zip!/countries/DE.sexp") ; Windows — keep the drive
(join (zip-path "/tmp/data.zip") "countries/DE.sexp")
```

Nickname: `stack-pathlib` only — not `path` (clashes with cl-fad / filepaths).

## Agent-tool operations (0.4.0, H2a)

Pure Lisp, no extra dependencies. Portable defaults on `filesystem` (memory and zip get them as-is); `local-filesystem` specializes where streaming or the OS matters.

```lisp
(read-range "big.bin" 1024 2048)              ; octets [START, END)
(read-lines "src/x.lisp" :start 10 :end 20)   ; → (values lines more-p), 1-based
(with-open-path (in "a.txt" :element-type 'character) (read-line in))
(with-open-path (out "log.bin" :direction :output
                     :if-exists :append :if-does-not-exist :create)
  (write-sequence octets out))                ; long-lived append stream (local, memory)

(content-hash "a.txt")                        ; "sha256:…" (SHA-256 via crypto-protocol)
(octets-hash #(97 98 99))

;; atomic (temp file + rename(2)) and compare-and-swap writes
(multiple-value-bind (p hash) (write-text "a.txt" "v1" :atomic t)
  (write-text p "v2" :expected-hash hash))    ; CONTENT-HASH-MISMATCH if it changed
(handler-bind ((content-hash-mismatch #'invoke-use-current))   ; or #'auto-overwrite
  (write-text "a.txt" "mine" :expected-hash :absent))

(file-stat-mode (stat "a.txt"))               ; kind / size / mtime / mode; lazy FILE-STAT-HASH

;; .gitignore / .ignore semantics (gitignore(5); verified against git)
(walk "." :ignore :auto)                      ; ignored dirs are pruned, .git (dir or file) always
(walk "/tmp" :limit 10000)                    ; bounded breadth-first walk: at most N listed entries
(rglob "." "*.lisp" :ignore (parse-ignore "build/"))
(grep "." "defun" :include "*.lisp" :max-results 50)   ; → (values matches truncated-p)
```

`grep` takes a literal string or a function `line → start | NIL`; `:regex t` goes through the hook `fs-grep-matcher`, which refuses by default (pathlib has no regex engine). Zip is read-only: `fs-write-atomic` signals `unsupported-operation`.

`fs-open` / `open-path` open `:direction :input` (default) or `:output`, for octets (default) or UTF-8 characters. Output takes `:if-exists` `:append` / `:supersede` / `:error` and `:if-does-not-exist` `:create` / `:error` (CL defaults `:error` and `:create`); local uses `cl:open`, memory a Gray stream writing through `fs-write-bytes`, other backends signal `unsupported-operation`.

## Snapshots and areas (0.5.0, R4a)

Pure Lisp, portable over the base protocol (local and memory backends).

A **snapshot** is a content-addressed manifest of a tree's regular files and symlinks (directories are not entries; symlinks are not followed). The manifest has a fixed text form: a `cl-stack-pathlib tree v1` header, then one `<mode> <hash> <n> <path>` line per entry, sorted by path. The modes are `100644`, `100755` and `120000`. The snapshot id is the `octets-hash` of that manifest, so the same tree gets the same id on every run, machine and backend. Only the owner execute bit counts toward the mode.

```lisp
(let* ((store (make-directory-snapshot-store "/var/snapshots"))  ; or a memory store
       (id (snapshot "proj/" :ignore :auto :store store)))
  (write-text "proj/README.md" "oops")
  (snapshot-changes id (snapshot "proj/" :ignore :auto :store store) :store store)
  (restore-snapshot "proj/" id :store store :ignore :auto))    ; → FS-CHANGE list applied
```

`restore-snapshot` checks that the manifest and every blob are in the store before it touches anything. A missing one signals `snapshot-not-found`. Ignored paths are never written or deleted, and directories the restore empties are removed. The directory store keeps each blob in `blobs/sha256/<2 hex>/<62 hex>` and writes it atomically.

An **area** is a writable copy of a base directory. Agents can edit it with anything (pathlib, `cl:open`, a shell), and each rescan finds the edits. It uses the racy-git rule: a file whose size or mtime changed, or whose recorded mtime falls within 2 s of the open time, is hashed.

```lisp
(with-area (a "proj/" :ignore :auto)          ; :mechanism :copy (the only portable one)
  (write-text (join (area-root a) "x.lisp") "(new)")
  (area-changes a)                            ; → ((:added "x.lisp" …))
  (handler-bind ((area-conflict #'invoke-skip-path))   ; or OVERWRITE / ABORT-COMMIT
    (close-area a :action :commit)))          ; → (values changes :committed)
```

`close-area` takes `:discard` (the default), `:keep` or `:commit`. A commit checks every changed path first. A path that changed both in the base and in the area, to different results, signals `area-conflict` with the restarts `overwrite`, `skip-path` and `abort-commit`. Nothing is written until every conflict is resolved, and the base paths the area did not change are never touched. Other mechanisms (`:clone`, `:overlay`, …) signal `unsupported-operation`; fs-backend repos specialize the same generics.

## UTF-8, globs and symlinks (0.6.0)

A pure-Lisp UTF-8 codec (RFC 3629) that behaves the same on every backend and implementation:

```lisp
(utf8-encode "héllo")                 ; → (simple-array (unsigned-byte 8) (*))
(utf8-length "héllo")                 ; → 6 octets
(utf8-decode #(#x61 #xC3 #x0A))       ; lenient: "a�\n" (one U+FFFD per maximal bad subpart)
(utf8-decode-strict octets :start 0 :end n)   ; signals UTF8-DECODING-ERROR
(utf8-decode chunk :partial t)         ; => text, index; a cut-short tail is left for the next chunk
(handler-bind ((utf8-decoding-error #'continue))   ; or (use-value "…")
  (read-text "maybe-latin1.txt"))
(read-text "x.txt" :errors :replace)  ; never signals
```

`utf8-decode-strict` rejects overlongs, surrogates, code points past U+10FFFF, stray or missing continuation octets and truncated sequences. It signals `utf8-decoding-error`, an `encoding-protocol:encoding-decode-error` (readers `utf8-decoding-error-octets` and `utf8-decoding-error-position`) with the restarts `use-value` and `continue`. `read-text` is strict by default now. `read-lines` and character streams from `open-path` decode leniently.

Glob patterns use fnmatch rules on each `/`-separated segment: `*`, `?`, `[a-z]`, `[!x]` and backslash escapes, none of which matches `/`. A `**` segment matches any number of directories. The same matcher runs on every backend, and names are compared as strings, so `[` in a file name is an ordinary character. `rglob` matches the pattern at any depth, and `match-p` follows `PurePath.match`.

```lisp
(glob "src/" "*.l*")         (glob "." "file?.txt")      (glob "." "[km]*")
(glob "." "**/*.lisp")       (rglob "." "m*.lisp")       (match-p "a/b/c.lisp" "b/*.lisp")
```

Symlinks behave as in `os.walk` / pathlib on every backend. `walk` lists a link to a file (or a dangling link) in FILES and a link to a directory in DIRS. It walks a directory link only with `:follow-symlinks t`, and never one that leads back to a directory being walked. `glob` and `rglob` list links but never descend directory links, and their results stay under the base as spelled. `grep` skips links, as ripgrep does by default. `load-ignore-files` (`:ignore :auto`) never follows a link. `symlink-p` is true for a directory-form pathname of a link (`out/`). Memory filesystems resolve symlinks in parent directories, so `/link-to-dir/file` works there as it does on local. Temp names made by `fs-make-temp` no longer collide within one second.

## Beneath a root (0.16.0)

Read, write, list and stat a path under a root so that no symlink and no `..` takes the call out of it, with no gap between the check and the use (#92). For tools that act for someone else, e.g. an agent's file tools.

```lisp
(read-bytes-beneath root "src/a.lisp")        ; => octets, "src/a.lisp"
(write-text-beneath root "new/b.txt" "hi" :expected-hash :absent)
                                              ; => hash, T, "new/b.txt"
(iterdir-beneath root ".")                    ; => (("src" . :directory) ("ln" . :symlink) ...), "."
(stat-beneath root "ln")                      ; => file-stat of the target, "src"
(open-beneath root "big.log")                 ; => octet input stream, "big.log"
```

- `relative` is walked one segment at a time. `..` may not climb above the root. A symlink is followed only when its target stays under the root, and on Windows not at all. Otherwise `path-escape` (a `path-error`; `path-escape-root`, `path-escape-reason`).
- A name that could mean something other than one entry of its directory is refused, never repaired: see the table below.
- The last value is the root-relative path of what was reached, `/` separated. On SBCL (Windows and macOS) it has the names as they are on disk: `"ASSETS/App.js"` answers `"assets/app.js"`, and on macOS another Unicode normalisation answers the entry's own (0.28.0), so comparing it with an allowed path is `string=`.
- Only regular files are opened, read or replaced: a FIFO, socket or device signals `path-error` and is never opened for a blocking read.
- Writes are atomic and compare-and-swap like `write-bytes :atomic t` (`content-hash-mismatch`, restarts `overwrite` / `use-current`). Missing parents are made. A final in-root link is written through.
- `:check fn` on `write-*-beneath` / `fs-write-atomic-beneath`: `fn` gets the resolved root-relative path once the walk has fixed the target, before any directory or file is made and outside the compare-and-swap lock. Signal (or exit non-locally) to refuse: the tree is unchanged. A permission check here sees the file the write will reach: when the path leads elsewhere by the time `fn` returns, it is called again with the new path. A refusal for `content-hash-mismatch` comes later and leaves the parent directories it made.

What `relative` may hold. The names are checked before any system call:

| In `relative` | `path-escape-reason` | Local, Windows | Local, macOS and Linux (SBCL) | Memory, zip, other Lisps on POSIX |
|---------------|----------------------|----------------|-------------------------------|-----------------------------------|
| `.`, an empty segment, a last `/` | | skipped | skipped | skipped |
| `..` | `:parent` above the root | goes back one resolved segment | the same; after a link, from its target | the same |
| a leading `/`, an absolute `path` | `:absolute` | refused | refused | refused |
| NUL | `:nul` | refused | refused | refused |
| `\` | `:separator` | refused | a plain character | refused |
| `:` (`C:`, `file:stream`, `file::$DATA`) | `:colon` | refused | a plain character | a segment `C:` is refused |
| a last dot or space (`a.txt.`, `...`, `.. `) | `:trailing` | refused | plain | plain |
| `CON`, `PRN`, `AUX`, `NUL`, `CONIN$`, `CONOUT$`, `COM1`-`COM9`, `LPT1`-`LPT9` (also with `¹²³`), any case, with or without an extension | `:device` | refused | plain | plain |
| characters 1 to 31, `* ? " < > \|` | `:character` | refused | plain | plain |
| a symlink or junction | `:link` | refused, wherever it leads (any reparse point, so an online-only cloud file too) | followed inside the root, refused out of it | followed inside, refused outside |
| an 8.3 short name (`LONGFI~1.HTM`) | `:alias` | refused | plain | plain |
| another case (`INDEX.HTML`) | | reaches the entry, the result has its real name | as the volume does; on macOS the result has its real name | another name |
| a directory found out of the root at the end of the walk | `:outside` | refused | refused | |

A `path` object made from `"assets\\app.js"` on Windows has two segments and is fine; the string is not. A drive, UNC (`\\server\share`), `\\?\` or `\\.\` path is refused for its first `\`, `/` or `:`, so no server or device is contacted.

| Where | Guarantee |
|-------|-----------|
| SBCL, macOS and Linux (local) | Race-free: `openat` + `O_NOFOLLOW` per segment from held directory fds, links read with `readlinkat`, the last directory's path checked (`F_GETPATH`, `/proc/self/fd`), temp file + `renameat` in that directory. A write compares the names once more after `:check` and starts over when one changed. Not covered: a directory moved by another process between that comparison and the `renameat`. |
| SBCL, Windows (local) | Race-free in the same way: each segment is opened by `NtCreateFile` in the held handle of its directory, a link as itself; the last handle's final path is compared with the root's; the object read, listed or described is the one checked, and a temp file is renamed by handle in the held directory. A write compares the names on disk again just before that rename. Not covered: a directory moved, or an 8.3 alias made, between that comparison and the rename, and a directory moved out of the root after a read has reached it. |
| Other Lisps (local) | Every symlink on the path is refused, then the plain path call runs (still check-then-use). |
| Memory, zip | The same rule by path, in-image. |

An absolute link target must spell the root as the kernel reports it (`/private/var/...` on macOS, not `/var/...`); other spellings are refused. A hard link to a file outside the root is not detected; a write replaces the name and leaves the other link alone.

## File locks and mapped files (0.25.0)

Advisory whole-file locks, as Python's `fcntl.flock` or Java's `FileChannel.lock`, and memory-mapped files as buffer-protocol buffers (#52).

```lisp
(with-file-lock (l "app.lock" :timeout 5)     ; exclusive by default
  (file-lock-held-p l))                       ; => T
(lock-file "app.lock" :mode :shared :timeout 0)   ; => #<FILE-LOCK shared …>, or FILE-LOCK-TIMEOUT
(unlock-file lock)                            ; => T, then NIL

(with-mapped-file (b "data.bin" :offset 3 :length 5)
  (buffer-protocol:buffer-to-vector b))       ; => the 5 octets from offset 3
(with-mapped-file (b "data.bin" :access :write)
  (setf (buffer-protocol:buffer-ref b 0) 72)
  (sync-mapped-file b))                       ; msync: READ-BYTES sees it
```

- Locks: `:shared` locks coexist; `:exclusive` excludes every other lock, in this image or another process. Each `lock-file` opens its own handle, so two locks in one image exclude each other. Not reentrant.
- `lock-file` creates a missing file (empty, 0666 minus umask) and never truncates or writes it. A directory is a `path-error`, a missing parent `missing-parent` (restart `create-parents`).
- A file that cannot be written (0444, another owner) is locked through a read descriptor (0.28.0): `:flock` in both modes, `:record` only `:shared`, as `fcntl` needs write access for an exclusive record lock.
- `:timeout` NIL waits forever, 0 tries once, a positive real waits that many seconds (polls at most 50 ms apart). Expiry signals `file-lock-timeout` (a `path-error`: `file-lock-timeout-mode`, `file-lock-timeout-timeout`) with `retry`, which waits again.
- `unlock-file` may run on any thread. A lock left open goes with its process.
- `map-file` returns a `:foreign` `:u8` buffer. `:read` mappings are read-only (`buffer-read-only-error` on a store); `:write` mappings are shared, so stores reach the file. OFFSET need not be page aligned. The range must lie inside the file: a mapping never grows it. LENGTH 0 gives an empty buffer without a mapping.
- `unmap-file` (or `buffer-protocol:release`) unmaps; a second `unmap-file` does nothing.

| Backend | Locks | Mapping |
|---------|-------|---------|
| Local, SBCL / CCL / ECL on POSIX | `:flock`: `flock(2)` on the lock's fd. `:record`: `fcntl(F_SETLK)` | `mmap(2)` `MAP_SHARED`, `msync(MS_SYNC)` |
| Local, SBCL on Windows | `LockFileEx` on a `CreateFileW` handle (both families) | `CreateFileMappingW` + `MapViewOfFile`, `FlushViewOfFile` + `FlushFileBuffers` |
| Local, ABCL | `:flock`: `open(2)` + `flock(2)` through CFFI. `:record`: `FileChannel#tryLock` | `mmap(2)` through CFFI |
| Memory | in-image lock table, one for both families | `unsupported-operation` |
| Zip, any backend without a method | `unsupported-operation` (`file-lock-family-unavailable`) | `unsupported-operation` |

Backends implement `fs-lock-file` / `fs-unlock-file` / `fs-lock-families` and `fs-map-file` / `fs-sync-mapped-file`.

### Lock families (0.26.0)

POSIX has two kinds of advisory lock, and whether they see each other depends on the OS. `lock-file` and `with-file-lock` take `:family` (#142):

```lisp
(lock-file "app.lock")                      ; :flock, the default, on every Lisp
(lock-file "db.lock" :family :record)       ; what lockf, the JVM and most databases take
(file-lock-family lock)                     ; => :FLOCK or :RECORD
(file-lock-families)                        ; => (:FLOCK :RECORD) on local and memory, NIL on zip
```

- `:flock` is the full level: `flock(2)` semantics (one lock per open file). `:record` is the weaker level: POSIX record locks (`fcntl(F_SETLK)`, whole file), which belong to the process. Anything else is a `type-error`.
- Both families on SBCL, CCL, ECL and ABCL; ABCL's `:flock` needs CFFI to reach libc (as `map-file` does), else `file-lock-families` answers `(:record)`.
- A family the filesystem cannot take signals `file-lock-family-unavailable` (an `unsupported-operation`; readers `file-lock-family-unavailable-family`, `file-lock-family-unavailable-available`) before any lock is tried. Restart `use-value` (a family) locks with that one instead.
- Record locks drop when the process closes *any* fd of the file. So the image keeps one fd per file while it holds `:record` locks on it, an in-image table keeps its own record locks apart, and the OS lock goes with the image's last record lock on the file. A `:flock` lock on that file releases its flock at once but closes its fd only then.
- Not covered: your own `open` / `close` of a record-locked file (`read-bytes`, `map-file`, …) still drops the record lock, as POSIX says. Every name of one file (hard links, symlinks) is one file in the table. A `:flock` descriptor of a record-locked file is kept for the next `:flock` lock on it and closed with the last record lock.

| OS | `:flock` against `:record` |
|----|----------------------------|
| Linux (local filesystems) | independent: neither excludes the other |
| macOS | exclude each other, across processes and within one process |
| Windows | exclude each other (both are `LockFileEx`) |
| other | not stated |

Memory: both families share one table, so they exclude each other. `fs-lock-file` takes a fifth argument, FAMILY.

## Probes follow the final link (0.6.1)

`exists-p`, `file-p`, `directory-p`, `readable-p`, `file-size`, `last-modified` and `stat` follow a symlink at the end of the path, as `stat(2)` does. They answer the same on the local and memory backends (zip archives have no links).

| Path | `exists-p` / `file-p` / `directory-p` | `file-size`, `last-modified`, `stat` |
|------|---------------------------------------|--------------------------------------|
| link to a file | T / T / NIL | the file's |
| directory, or link to one | T / NIL / T | `file-size` 0 (= `stat` `:size`), `stat` is `:directory` |
| dangling link | NIL | `path-not-found` |
| link cycle | NIL | `symlink-loop` (a `path-error`, ELOOP) |

**0.30.1:** threads and processes that work on one path at the same time. What changes for a caller:

- `mkdir` with `:exist-ok t` (the default) answers the directory whoever made it first; before, a directory that another thread had just made could be reported as "a file is in the way" (#174). With `:exist-ok nil` exactly one of several callers makes the directory.
- Windows: a file can be read while an atomic write puts it in place, and an atomic write goes through while the file is read (#173).
- Reading a file that is there and cannot be opened signals `path-error` from every reader (`read-range`, `read-lines`, `content-hash`, `open-path`, ...), a link cycle `symlink-loop`; before, some let the Lisp's own `file-error` through.

**0.29.1:** the per-path lock of compare-and-swap writes and the lock around the in-image lock table come from `concurrency-protocol` (new dependency); the private spin lock is gone (#170). A waiting thread blocks, it no longer polls.

**0.29.0:** paths, times and links on Windows. What changes for a caller:

- On the local filesystem of Windows `absolute-p` is false for a path without a drive (`/srv`), as in Python's pathlib; `absolute` adds the drive of `:defaults` or the current one, and `as-uri` keeps the drive (#158). A backend says what is absolute with `fs-absolute-p`.
- SBCL on Windows: `set-mtime` sets the time. `create-symlink` and `read-symlink` work, the latter for junctions too; without developer mode or the privilege `create-symlink` signals a `path-error` that says so. `unlink` removes a link to a directory (#162).
- SBCL on Windows: an atomic write replaces a file that another reader has open for sharing deletion, which `MoveFileExW` alone refuses.
- Only links and junctions count as links on Windows. A cloud file or a deduplicated file is a file, also beneath a root (#164).
- CCL: a name with `;` or `:` keeps its spelling in listings, `as-posix`, `name` and `extension`, and on disk (#167).
- The internals `%wild-pattern` and `%name-matches-p` are gone (#124). A backend with its own `fs-glob` matches with `match-p`.

**0.28.0:** fixes for locks, writes and archives. What changes for a caller:

- `lock-file` locks a file it may only read (#144). A missing parent directory is `missing-parent` in both families, on every Lisp and on Windows (#150). Record locks go by file identity, so a link to a locked file is the locked file (#143). An error of a `:record` lock is signalled with no lock of the library held (#149). `:flock` locks under a held `:record` lock reuse one descriptor (#152).
- Compare-and-swap writes take one lock for every spelling of a path: links and junctions on the way, another case, a short name (#159).
- Beneath a root on macOS the resolved path has the names on disk, and on macOS and Linux a write starts over when a directory is renamed during `:check` (#161).
- A zip listing leaves out entries whose name has no path: a `\`, a drive, an empty, `.` or `..` segment (#160). `write-zip-file` takes a string like every other function, so `"C:/x/a.zip"` works (#163).
- ABCL maps files on macOS and Linux only, elsewhere `map-file` is `unsupported-operation` (#143); its flock descriptors are close-on-exec (#151).

**0.27.0:** the operations beneath a root confine to it on Windows, and in the memory backend (#157). Before, a `\`, a drive letter or a swapped directory took a read or a write out of the root, and `INDEX.HTML`, `index.html.`, `index.html::$DATA` or `LONGFI~1.HTM` reached `index.html` or its like under a name no check would know. What changes for a caller:
- New reader `path-escape-reason`. The report of `path-escape` says "is refused beneath the root".
- On Windows the names in the table under "Beneath a root" are refused with `path-escape`. A `\` as separator in a string is one of them: use `/`, or pass a `path`. Device names, `*` and `?` were `path-not-found`.
- On Windows the resolved path, what `:check` gets and `file-stat-path` have the names on disk, and a write over an existing file keeps its name.
- In the memory and zip backends a segment with a `\`, or a drive letter with its colon, is refused.
- On Windows the operations no longer go through `fs-open` or `fs-write-atomic` of a subclass of `local-filesystem`, as on macOS and Linux.
- `file-stat-hash` of a `stat-beneath` result reads the file beneath the root; `iterdir-beneath` lists each name once and never `..` (a zip may hold both).

**0.24.1:** st_mode file types are named constants with one `%mode-kind` reader in the local backend (part of #119). Behaviour unchanged.

**0.24.0:**
- `which` / `resolve-command-line` ask the backend: `fs-executable-p` has a default on `filesystem` (an execute bit in `fs-stat`'s mode; no modes: any regular file), and the new generic `fs-program-extensions` gives the `:pathext :default` list (local: `PATHEXT` on Windows) (#126). Memory and zip files now answer `executable-p` T.
- `fs-write-atomic` is a template on `filesystem`; a backend supplies `fs-atomic-write-target` and `fs-atomic-replace` (#130). It returns the absolute path on every backend. Watch and clone mechanisms share one registry; a bad registration argument is a `type-error`.
- `snapshot-manifest-octets` signals `snapshot-error` for the faults the parser rejects, including an entry under a symlink entry (#125).
- One tree visitor for `rmtree`, `copytree`, snapshots, areas and the local tree copy, one stat per entry (#122). `copytree` copies links as links (as `fs-copy`) and works across filesystems (memory or zip to disk).

**0.23.5:** the plain forwarding facade functions (probes, `iterdir`, `mkdir`, `rename-path`, `read-range`, `stat`, `set-mtime` and others) come from one internal definer, so each has a docstring and its restart wrapping is stated in one line (#121). Exports and behaviour unchanged.

**0.23.4:** `readable-p`, `writable-p` and `executable-p` on the local filesystem ask access(2) (java.nio `Files` on ABCL) on every Lisp (#127). Nothing is opened or written: a FIFO answers at once, `writable-p` on a directory checks that directory, and a missing path is writable when its parent allows creating it. `executable-p` follows the caller's permissions, not the owner bit. Windows SBCL keeps the open/probe fallback.

**0.23.3:** the Gray-stream names are imported once in the package, per Lisp; the in-memory stream classes and methods use plain names (#123). No behaviour change.

**0.23.2:** the `invoke-*`, `auto-*` and `with-auto-*` restart helpers come from one internal definer, so each has a docstring and the same decline rule (#120). Names unchanged.

**0.23.1:** a compare-and-swap `write-text-beneath` takes the target's mode from the check's own inspection instead of reading it again, and a target that cannot be opened keeps its mode through an lstat by the directory's path only while that path still names the directory the walk holds; otherwise the walk retries (#107).

**0.23.0:** a backend implements primitives and the protocol owns the rest (#116). `fs-parse`, `fs-join`, `fs-parent`, `fs-name` and `fs-normpath` have POSIX default methods on `filesystem`. `fs-walk` has one default method over the new `fs-list-directory` (`(values files subdirectories)`; default: `fs-iterdir` split by `fs-directory-p`), so every backend's walk offers `continue` for an unreadable directory. `read-only-filesystem` is a mixin whose mutating methods signal `unsupported-operation`; the condition names the generic in `unsupported-operation-operation`; `zip-filesystem` uses it. Extension points are exported: `fs-create-exclusive` (was `%fs-create-temp`), `fs-set-executable`, `fs-copy-file-content` and `fs-beneath-refuses-links-p`. Local `mkdir` where a file or dangling link is in the way signals `path-exists-error` (restart `continue`), as memory does.

**0.22.0:** text and URIs go through encoding-protocol 0.17 (#118). `read-text` / `write-text` take any encoding-protocol charset (`:encoding :latin-1`); an unknown one signals `encoding-protocol:encoding-unknown-encoding`. `utf8-decoding-error` is an `encoding-protocol:encoding-decode-error` (make it with `:source` / `:position`); the `utf8-*` functions are thin wrappers. `file:` URIs are percent-decoded (`file:///tmp/a%20b` is `/tmp/a b`), a host other than `localhost` is a `path-error`, and `as-uri` percent-encodes the path as UTF-8, as Python's `as_uri`. The archive half of a `zip:` URI is UTF-8 percent-encoding, so non-ASCII archive names round-trip. The pre-0.6 `utf8-octets-to-string` / `utf8-string-to-octets` internals are gone.

**0.21.0:** failures are no longer quiet (#117). Local `walk` signals `path-error` (with `:cause`) for a directory it cannot read; restart `continue` walks on with it as empty. `iterdir` signals the same. `same-p` compares file identity, so two hard links are the same; it falls back to paths only when one side does not exist. A ZIP archive that cannot be opened signals `path-error` (or `path-not-found`) with `:path` and `:cause`. `mkdir :exist-ok nil` on an existing directory offers `continue` (use it), no longer `overwrite`: `overwrite` always means "replace the target". The `auto-*` handlers decline by returning; a recovery restart outside `with-path-restarts` signals a `control-error`.

**0.20.1** fixes output through dangling links with `:if-does-not-exist :error` (#113). Closed memory streams reject further writes (#114).

**0.20.0:** `fs-open` / `open-path` support `:direction :output` with `:if-exists` `:append` / `:supersede` / `:error` and `:if-does-not-exist` `:create` / `:error`, for octets and UTF-8 characters, on local and memory filesystems (#45). A long-lived append stream no longer opens and closes the file per write; memory uses a Gray stream writing through `fs-write-bytes`, so subclasses can inject failures. Existing files with `:if-exists :error` signal `path-exists-error`; missing ones with `:if-does-not-exist :error` signal `path-not-found`. Other backends keep signalling `unsupported-operation`.

**0.19.0:** `walk` and `fs-walk` take `:limit N`: stop after at most N listed files and directories, walking breadth-first. A directory whose entries exceed the remaining budget is cut to fit and not descended, so a large tree costs only the listed entries (#59). `:limit 0` returns NIL; without `:limit` the walk is unchanged (depth-first, `:top-down` / bottom-up).

**0.18.0:** `write-bytes-beneath`, `write-text-beneath` and `fs-write-atomic-beneath` (every method) take `:check`, a function of the resolved root-relative path called once after the walk has fixed the target (links followed) and before anything is created, missing parent directories included. A non-local exit from it leaves the tree unchanged and its condition propagates; its value is ignored. On the race-free walk a retried walk calls it again only when it reaches a different target. `:check nil` is the 0.17.2 write (#109, for agent-tools#29).

**0.17.2:** a NUL in the root or the relative path of `open-beneath`, `stat-beneath`, `iterdir-beneath` or `write-*-beneath` (and in a segment handed to an `fs-*-beneath` method) signals `path-escape` before any system call. A C string ends at a NUL, so `"..\0"` used to reach the OS as `".."` and `stat-beneath` returned the parent of the root (#102).

**0.17.1:** `write-text-beneath` / `write-bytes-beneath` take the existing target's mode with metadata only instead of reading the whole file, and a compare-and-swap write hashes the old content once per check (streamed through the hasher) and reuses that inspection for the write. The `content-hash-mismatch` `overwrite` / `use-current` restarts and mode retention are unchanged; the test suite uses `rove-fixtures` for its backend and umask fixtures.

**0.16.2:** the clone suite depends on `cl-stack-unicode` for its NFC comparison instead of the cl-unicode backend, so it gets ICU where cl-stack-icu has natives, else the Lisp's own tables ([cl-stack#932](https://github.com/egao1980/cl-stack/issues/932)). The main system has no Unicode dependency.

**0.16.0:** operations beneath a root: `open-beneath`, `read-bytes-beneath`, `write-bytes-beneath`, `write-text-beneath`, `iterdir-beneath`, `stat-beneath`, condition `path-escape` (#92; see "Beneath a root").

**0.15.1:** a CL pathname and a string name the same path (#95). A pathname's device `NIL` and a parsed string's `:UNSPECIFIC` meant "not relative": `(relative-to-p "/a/b/c" #p"/a/b/")` was `NIL`, so was `(relative-to-p (under root "c") root)` for a pathname `root`. `relative-to`, `relative-to-p` and `same-p` now give the same answer for any mix of string, pathname and path arguments, and `path-pathname` of a path made from a pathname is `EQUAL` to the one made from the string (its device is `:UNSPECIFIC`, `NIL` on ECL; a version `:NEWEST`, as ECL's `#p` has, becomes `NIL`).

**0.15.0** (2026-12-17 review fixes):

- New: `(local-filesystem)` returns the shared local filesystem (the one `file://` and the default `*filesystem*` use; `path-equal` compares filesystems by identity). `path-error-cause` is the OS condition behind a `path-error`, or NIL. A `memory-filesystem` subclass made with `make-instance` has its root (#91).
- `rename-path` / `move-path` to a name with no extension keep that name: `a.txt` -> `b` gave `b.txt` (#85).
- `restore-snapshot` refuses a manifest path with an empty, `.` or `..` segment, a backslash or NUL, and a path under a symlink entry; it never writes or removes through a link in the tree (`snapshot-error`) (#86).
- `rmtree` removes dangling links and link cycles (it failed with "Directory not empty") (#87).
- Names and link targets with `*`, `?` or `[` reach the OS as written: `mkdir`, `create-symlink`, `read-symlink`, `executable-p`, directory paths, tree copies (#88).
- A file that is there but cannot be deleted, read or written signals `path-error` with `path-error-cause`, not `path-not-found` / `missing-parent`; `unlink :missing-ok t` no longer hides it, and `with-auto-create-parents` no longer loops (#89).
- `make-temp-file` / `make-temp-directory` create exclusively, mode 0600 / 0700 (mkstemp / mkdtemp), and never return a path that was already there (#90).

**0.14.10** fixes dotfile suffixes (#80). Leading dots belong to the stem. `(suffixes ".gitignore")` returns `NIL`, `(suffixes ".env.local")` returns `(".local")`, and `(suffixes ".cache.tar.gz")` returns `(".tar" ".gz")`.

**0.14.9:** `relative-to` compares names with case on every Lisp (#77): on CCL `(relative-to "/a/Docs/x" "/a/docs")` gave `x`; it now signals `not-relative-error`. On ABCL `..` stays in the result (`b/../c/x` was `b/c/x`).

**0.14.8:** the test suite passes on ABCL (#67), which CI now runs. The local backend uses java.nio.file on ABCL: symlinks (create, read, `symlink-p`, dangling ones listed), `stat` modes and mtimes, `chmod`, rename, `executable-p` / `readable-p`, and atomic writes create the temp file with its mode (`Files.createFile`). `unlink` removes a dangling link, and `copy` leaves no `.bak` (ABCL's `:rename-and-delete` keeps one). `utf8-encode` / `utf8-length` read a surrogate pair as one code point where strings are UTF-16 (ABCL). `open-path` of octets on memory and zip works there too. A JVM cannot set the umask, so the umask table test skips on ABCL.

**0.14.7:** the test suite passes on CCL (#67), which CI now runs. CCL gets the local backend's OS calls (stat/lstat, symlink, readlink, chmod, umask, mkdir, rename, readdir) through `external-call`, so symlinks, permission bits and dangling links work there as on SBCL and ECL. Paths keep `..` (`/a/b/../c`; CCL's `make-pathname` folded it away), `name` of `.gitignore` is `.gitignore`, `write-bytes` over an existing file keeps its mode, and `open-path` of octets on memory and zip works (Gray streams). As on ECL, `/..` is `/`.

**0.14.6:** faster local filesystem probes on Windows SBCL (#44). `stat`, `exists-p`, `file-p` and `directory-p` use one GetFileAttributesExW call (was `probe-file` plus a file open), and listings read FindFirstFileW data instead of probing each entry. A full area rescan of 2000 files on windows-latest: 2.67 s -> 0.33 s; `stat` 0.56 -> 0.014 ms per file. Results are unchanged; `stat` of a directory now has its mtime, as on POSIX.

**0.14.5:** a case-only rename (`README.md` -> `readme.md`, `Docs` -> `docs`) on a case-insensitive volume (macOS, Windows) renames the file or directory, also with `:replace nil`: the target that "exists" is the source itself. ECL signalled "already exists" there; it now uses rename(2), as SBCL does (#48).

**0.14.4:** area clean-up survives a failing journal close or copy delete (#42). A failed `fs-open-area` deletes the copy even when `journal-close` signals; so do discard and commit. A commit that wrote the base leaves the area closed when the clean-up fails. A discard leaves it open with the journal detached: `fs-area-changes` rescans instead of signalling `journal-error`.

**0.14.3:** the clone suite (`cl-stack-pathlib/clone-suite`) compares names modulo NFC, through `unicode-protocol` (now a dependency of the suite, with `unicode-backend-cl-unicode`). A copy to HFS+ (or a share that stores NFD) renames `é.txt` to its NFD form; the metadata law no longer reports it as one file removed and one added. A real rename is still a failure. The equivalence law still compares area changes by exact name (#49).

**0.14.2:** a compare-and-swap write (`fs-write-atomic` / `write-bytes :expected-hash`) is atomic within one image: the local and memory backends hold a per-path lock (striped, on `atomic-protocol` flags) around the hash check and the rename or table update, so of two CAS writes with the same expected hash one wins and the other signals `content-hash-mismatch`. The condition is signalled after the lock is released. Across processes it stays best-effort (#51); other spellings of the path take the same lock since 0.28.0.

**0.14.1:** local `iterdir` / `walk` list a dangling symlink (relative or absolute target) on unix SBCL: the directory is read with `readdir(3)`, names as given, since SBCL's `directory` drops a link it cannot resolve. Snapshots, area rescans and `close-area :discard` now see such links; a discard no longer fails with "Directory not empty" (#41). The clone and journal suites cover dangling links and a `..` link in a renamed directory again (#47).

**0.14.0:** `fs-write-atomic :mode` / `write-bytes :mode` create the temp file with `open(2)` `O_CREAT|O_EXCL|O_WRONLY` and the mode (SBCL, ECL, CCL on POSIX), so a 0600 secret is never readable, not even before the rename. The umask applies, as in Python's `os.open`: `:mode #o666` under umask 022 gives 0644 (was: chmod to the exact bits). With no `:mode`, an existing file's mode is kept: the temp is created 0600 (`mkstemp`) and then set to that mode exactly. Lisps with no `open(2)` binding create with the default and chmod before the rename; Windows has no mode bits. Expected modes come from Python (`tests/fixtures/umask-modes.sexp`, 28 of 28 agree) (#68).

**0.13.0:** `file-identity` / `fs-file-identity` name the file itself, as Python's `os.stat` `(st_dev, st_ino)`: a list of integers, compared with `equal`. `same-file-p` is `os.path.samefile`. Local backend: device + inode on POSIX (SBCL, CCL, ECL, ABCL), volume serial + file index on Windows SBCL. An in-place write or a rename keeps the identity; a file renamed over the path is another file. `:follow-symlinks nil` gives a link's own identity. A missing path signals `path-not-found`; the memory and zip backends, and a Lisp without a binding, signal `unsupported-operation` (never a made-up value).

```lisp
(let ((id (file-identity "lib.so")))
  (reinstall)
  (equal id (file-identity "lib.so")))   ; T when the file was left in place
(same-file-p "a.txt" "link-to-a")        ; → T
```

**0.12.2:** Digest hex comes from encoding-protocol 0.9.0 `encode-base16 :case :lower`. A 64-octet `octets-hash` takes about 1.1 µs on SBCL (was 2.3 µs). Digest strings are unchanged.

**0.12.1:** SHA-256 comes from crypto-protocol (0.6.0 or later): its built-in pure-Lisp code, so no crypto backend is needed; a loaded backend (ironclad, openssl) takes over. pathlib no longer carries its own copy. The new dependencies (crypto-protocol, asn1-protocol, ip-protocol) are first-party with no third-party ones; they add about 25 ms to a load from fasls. Digest strings are unchanged (crypto-protocol#23).

**0.30.0:** Miser on macOS and Linux (#99). Links, `stat` modes and times, `file-identity`, `chmod`, `umask`, `access`, exclusive creation and rename go through the C library, as on SBCL. Before, `symlink-p` answered NIL for every path there and a rewritten file lost its mode. File locks, `map-file` and streams on memory and zip files signal `unsupported-operation` on Miser (#175).
- A name with a NUL is refused with `path-error` when the path is made, on every Lisp and backend (#176). The system calls end a name there, so `f.txt<NUL>.png` read and wrote `f.txt`.

**0.29.2:** only `crypto-protocol/digest` is loaded, without asn1-protocol and the key files (about 1.35 MB of heap less). If your code uses certificates or keys, depend on `crypto-protocol` yourself.

**0.12.0:** `which` tries the `PATHEXT` extensions on Windows, as `shutil.which` does: `(which "node")` finds `node.exe`. The new `:pathext` key sets the list; the default applies to the local filesystem on Windows only.

**0.11.1:** UTF-8 decoding delegates to encoding-protocol 0.8.1 (`decode-utf-8-chunk`, `utf-8-sequence-length`), so the stack has one UTF-8 decoder. Same API, answers, condition and restarts (#61).

**0.11.0:** `utf8-decode :partial t` decodes octets that arrive in chunks: a sequence cut short by `end` is left undecoded, and the second value is the index after the decoded octets. This codec is the stack's dependency-free UTF-8 (agent-tools and doc-extract-render call it). `zip://` paths decode `%XX` escapes as UTF-8 (was one character per octet). `fs-mkdir` on implementations other than SBCL/ECL uses `ensure-directories-exist` (no `mkdir` process). All temp names share one OS-seeded random state (#50).

**0.10.3:** memory symlinks match symlink(2). `create-symlink` keeps a relative target as given (`read-symlink` answers `a.txt`, not `/a.txt`), and following it reads it from the link's directory, so the link keeps working after its directory is moved or copied. `..` in a path or a link target goes up from the real directory reached so far, as on local (#56).

**0.10.2:** `fs-copy` / `copy-path` of a directory copies the tree on local too, as memory always did (local used to fail with a stream error): the target becomes a directory, entries already there and not in the source stay, files are overwritten, symlinks are copied as links, a file or link in the way of a directory is replaced. A file that would replace a directory (the target itself, or inside a copied tree) signals `path-error` before any change, on both backends (#54). `copytree` is unchanged.

**0.10.1:** `fs-copy` / `copy-path` and `fs-rename` / `rename-path` of a directory onto itself or a descendant (links resolved) signal `path-error` before any change, on memory and local: no file replaced, no missing parent made, also under `with-auto-create-parents`. Renaming a directory onto itself stays a no-op. `fs-clone-tree` now resolves links for its "destination inside the source" check too (#53).

**0.10.0 (R4c-0, contract; implementation pending):** copy-on-write clones. `clone-tree src dst &key ignore mechanism` / `fs-clone-tree` and `clone-file src dst &key mechanism replace` / `fs-clone-file` make an independent copy (content, symlinks as links, permission bits, mtimes; ignored paths left out) and return a `clone-report` (mechanism, reason, cloned / copied counts, per-file fallbacks). `:mechanism :auto` (default) uses the best clone mechanism available for the two directories, else the portable copy with a reason (`:no-mechanism`, `:unsupported-volume`, `:cross-volume`, …); `:copy`, `:clone` or a registered name are strict. The `fs-backend-*` repos register mechanisms with `register-clone-mechanism` (`clonefile`, `FICLONE`, ReFS block cloning); `clone-supported-p` asks first. `fs-set-mtime` / `set-mtime` set mtimes (SBCL unix, memory). Areas are built with `fs-clone-tree`: `open-area` now defaults to `:mechanism :auto`, `area-mechanism` is `:clone` or `:copy`, and `area-clone-report` says how. The laws (metadata, independence, equivalence with `:copy`, cross-volume fallback) are the reusable suite `cl-stack-pathlib/clone-suite` (`run-clone-suite mechanism`).

**0.9.0 (R4b-0, contract; implementation pending):** change journals. `fs-watch` returns a `journal`, and `journal-drain` (`:settle`, default `*journal-settle*` = 0.05 s) returns `(values relative-paths complete-p)`: the sorted paths touched since the last drain, or `(values nil nil)` meaning "rescan everything". `journal-close` is idempotent and `journal-mechanism` names the mechanism. Without an OS backend the journal is `:poll`, which always answers "rescan". The `fs-backend-*` repos register faster mechanisms with `register-watch-mechanism`. `open-area … :journal :auto` attaches one when a real mechanism is available, and `area-changes` then re-examines only the drained paths (`:rescan t` forces the full rescan; a commit always uses it). The law, journal = full rescan, is the reusable suite `cl-stack-pathlib/journal-suite` (`run-journal-suite mechanism`), which every backend runs.

**0.8.0:** snapshot-store garbage collection: `snapshot-store-ids` (every blob id, sorted), `snapshot-store-delete` (→ T when it was there; idempotent) on the memory and directory stores, and `snapshot-reachable-ids` (manifests + entry blobs of a list of snapshots; a missing manifest signals `snapshot-not-found`) for the mark phase.

**0.7.0:** `fs-chmod fs path mode` / `(setf (fs-mode fs path) mode)` set permission bits (sb-posix / ECL chmod on unix; a no-op returning NIL on memory, zip and Windows); `fs-mode` reads them. `fs-write-atomic`, `write-bytes` and `fs-restore` / `restore-snapshot` take `:mode` (bits, or for restore a function of the relative path); on restore the snapshot entry's execute bit is applied on top. `:ignore :auto` ignores `.git` whether it is a directory or the `.git` file of a linked worktree / submodule.

`file-size` of a directory is 0 on the local, memory and zip backends (0.6.2), as its `stat` `:size`; it is never the local `st_size` of the directory and never `path-not-found`.

`symlink-p` and `(stat p :follow-symlinks nil)` stay the `lstat(2)` view. On SBCL, local `file-p` / `exists-p` used to be true for a dangling link, because `probe-file` falls back to `lstat`. They now use `stat(2)` wherever there is a binding (SBCL and ECL on unix).

## Amalgamates

| Source | Ideas |
|--------|--------|
| Python pathlib | Path value, absolute vs resolve, glob/walk, IO helpers |
| Java NIO.2 | FileSystem SPI, Path bound to FS, Files.* ops |
| fosskers/filepaths | join/name/base/extension clarity |
| ppath | abspath/realpath split, expanduser |
| cl-fad / UIOP | portable probes, copy, temp |

## Protocol (backends)

Specialize generics on `filesystem`: `fs-parse`, `fs-join`, `fs-exists-p`, `fs-read-bytes`, `fs-mkdir`, …  
Default `*filesystem*` is `local-filesystem`.

## Tests

```bash
sbcl --eval '(asdf:load-asd "cl-stack-pathlib.asd")' \
     --eval '(asdf:test-system "cl-stack-pathlib")'
```

## Publish

Source-only OCI publish is centralized in [`cl-stack-systems`](https://github.com/egao1980/cl-stack-systems)
(`imports/cl-stack-pathlib/qlfile` pin + shared `publish.yml`). Packaging metadata lives in the `.asd`
(`auto-package-spec`):

```bash
gh workflow run publish.yml -R egao1980/cl-stack-systems -f import=cl-stack-pathlib
```

