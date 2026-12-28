(defsystem "cl-stack-pathlib"
  :version "0.30.1"
  :description "CLOS paths + pluggable filesystems (pathlib/NIO-style) for cl-stack"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("uiop" (:feature :sbcl "sb-posix")
               (:feature :miser (:require "miser-ffi"))
               "compression-protocol" "compression-backend-chipz"
               (:version "encoding-protocol" "0.17.0")
               (:version "process-protocol" "0.12.0")
               ;; SHA-256 (built in, no backend needed) and hex
               (:version "crypto-protocol/digest" "0.12.0")
               ;; per-path locks for compare-and-swap writes, the in-image lock table
               (:version "concurrency-protocol" "0.4.0")
               ;; release flags and the table of mapped files
               (:version "atomic-protocol" "0.1.2")
               ;; MAP-FILE returns a :FOREIGN buffer
               (:version "buffer-protocol" "0.4.0")
               ;; ABCL has no FFI of its own: mmap through CFFI (JNA)
               (:feature :abcl "cffi"))

  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "utf8")
               (:file "protocol")
               (:file "path")
               (:file "hash")
               (:file "path-lock")
               (:file "registry")
               (:file "ignore")
               (:file "walk")
               (:file "miser" :if-feature :miser)
               (:file "local")
               (:file "memory")
               (:file "facade")
               (:file "zip")
               (:file "os-file")
               (:file "lock")
               (:file "mmap")
               (:file "extensions")
               (:file "beneath")
               (:file "local-beneath")
               (:file "win32-beneath")
               (:file "snapshot")
               (:file "journal")
               (:file "clone")
               (:file "area"))
  :in-order-to ((test-op (test-op "cl-stack-pathlib/tests"))))

(defsystem "cl-stack-pathlib/journal-suite"
  :description "R4b journal law: the scripted edit corpus every fs-watch mechanism runs"
  :depends-on ("cl-stack-pathlib" "uiop")
  :pathname "tests"
  :components ((:file "journal-suite")))

(defsystem "cl-stack-pathlib/clone-suite"
  :description "R4c clone laws: equivalence with :copy, independence, metadata; every clone mechanism runs it"
  ;; Names are compared NFC-normalized: HFS+ and some shares store NFD (#49).
  :depends-on ("cl-stack-pathlib" "uiop"
               (:version "unicode-protocol" "0.2.0")
               ;; ICU where cl-stack-icu has natives, else the Lisp's tables (cl-stack#932)
               (:version "cl-stack-unicode" "0.1.0"))
  :pathname "tests"
  :components ((:file "clone-suite")))

(defsystem "cl-stack-pathlib/tests"
  :depends-on ("cl-stack-pathlib" "cl-stack-pathlib/journal-suite"
               "cl-stack-pathlib/clone-suite" (:version "rove" "0.15.1") "rove-fixtures"
               "buffer-protocol"
               (:version "concurrency-protocol" "0.4.0"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "pure-path-test")
               (:file "boost-path-test")
               (:file "normalize-test")
               (:file "designator-device-test")
               (:file "fs-ops-test")
               (:file "restarts-test")
               (:file "uri-zip-test")
               (:module "fixtures"
                :components ((:static-file "gitignore-corpus.sexp")
                             (:static-file "gitignore-cases.txt")
                             (:static-file "gen-gitignore-corpus.py")
                             (:static-file "umask-modes.sexp")
                             (:static-file "gen-umask-modes.py")))
               (:file "h2a-support")
               (:file "hash-test")
               (:file "read-range-test")
               (:file "open-output-test")
               (:file "atomic-write-test")
               (:file "cas-race-test")
               (:file "mkdir-race-test")
               (:file "ignore-test")
               (:file "walk-ignore-test")
               (:file "grep-test")
               (:file "stat-test")
               (:file "file-identity-test")
               (:file "r4a-support")
               (:file "snapshot-test")
               (:file "area-test")
               (:file "utf8-test")
               (:file "glob-test")
               (:file "symlink-walk-test")
               (:file "walk-limit-test")
               (:file "final-link-test")
               (:file "symlink-p-test")
               (:file "mode-test")
               (:file "create-mode-test")
               (:file "store-gc-test")
               (:file "journal-fakes")
               (:file "journal-test")
               (:file "clone-fakes")
               (:file "clone-test")
               (:file "copy-rename-guard-test")
               (:file "case-rename-test")
               (:file "copy-directory-test")
               (:file "symlink-relative-test")
               (:file "dangling-symlink-test")
               (:file "rescan-timing-test")
               (:file "review-fixes-test")
               (:file "beneath-test")
               (:file "beneath-check-test")
               (:file "beneath-confinement-test")
               (:file "command-line-test")
               (:file "handler-test")
               (:file "access-test")
               (:file "backend-protocol-test")
               (:file "lock-mmap-test")
               (:file "lock-family-test")
               (:file "lock-files-test")
               (:file "windows-local-test"))
  :perform (test-op (o c)
                    ;; A run that finds no tests fails (#141: the ABCL leg ran 0 tests).
                    (let ((no-tests (find-symbol* '#:no-tests-found '#:rove)))
                      (handler-bind ((warning (lambda (w)
                                                (when (typep w no-tests)
                                                  (error "no tests ran for ~A: ~A"
                                                         (component-name c) w)))))
                        (unless (symbol-call :rove :run c)
                          (error "tests failed for ~A" (component-name c)))))))
