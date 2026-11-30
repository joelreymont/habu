---
title: Reject FFI calls a cross-build runs on its host
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T09:22:02.510270+01:00"
---

Problem: a cross-build runs the boot files on its host compiled with the target's constants (tools/hb-build-core.f KERNEL-BODY STARTUP), and src/lib/ffi-abi.f binds the target's OS into the call: PROCESS-HANDLE (:320, -2 on macOS), the errno accessor ERRNO-SYMBOL$ (:545, :748), LIBRARY-NAME$ (:565), PROCESS-WIDE (:502). So an FFI call reached at build time in a macOS cross-build on Linux calls dlsym(-2, "__error") and faults in ld.so (exit 139) instead of a rejection; the planned call follows the target's ABI too. Joel 2026-11-12: 'the target must never require anything to run on the host'. Reproducer: a boot file whose build-time path calls a FUNCTION: word (arena.f on heap.f did, at 2ebb7564), then hb --load tools/hb-build.f -- --target macos-aarch64 --engine -o X on Linux. Acceptance: a cross-build that runs a FUNCTION: word on its host is rejected by name (E-TARGET-WORD), as test/cross-engine-build.f checks for MAIN-BASE; native builds run them as today. Depends: none.
