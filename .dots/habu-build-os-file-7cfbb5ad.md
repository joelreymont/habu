---
title: Build os-file-map-test for macOS without a crash
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T13:08:29.723046+01:00"
---

Problem: in a cross-build the build process runs the host copy of FFI:ERRNO (OS-FILE:ERRNO exports it), which resolves the target's errno symbol and handle (src/lib/ffi-abi.f OWN-HANDLE ~370 reads HB-TARGET-MACOS?, ERRNO-SYMBOL$ ~793, declared at ~1021) through the host's dlsym: for macos-aarch64 glibc reads through handle -2 and faults (rc 139, no rejection; reproducer /tmp/jerry-bugs/maccrash-repro.f); Linux to Linux works by coincidence. The same class: every hand-written binding resolving through the FN table (CALL-n/CALLEE, DLOPEN/DLSYM, PROCESS-WIDE, LIBRARY-NAME$). docs/xcomp.md: a FUNCTION: declaration is a target word; what top level needs from the C library the running engine supplies as primitives. Acceptance: a new engine primitive errno-cell ( -- ^n ) (name approved by Joel 2026-12-22), the calling thread's C errno, which FFI:ERRNO and ERRNO-CLEAR use; FFI's other hand-written C bindings are target words, so a cross-build that runs one is rejected E-TARGET-WORD by name; the reproducer builds for macos-aarch64; tests. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-maccrash.
