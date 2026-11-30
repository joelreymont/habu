---
title: Run a Windows x64 program
status: open
priority: 2
issue-type: task
created-at: "2026-10-03T22:32:29.013488+03:00"
---

Goal: Habu programs run on Windows x64 as they do on linux-x86-64, then the
apps (Zen, Tender, Maki, niwa, dots, kiba, zzusage). Step 1: on Linux arm64,
`hb-build.f -- --target windows-x86-64` cross-builds a stripped PE whose
`: MAIN ( -- ) 42 . ;` prints `42` and a newline, nothing on stderr, status 0,
run on Windows; cold and warm builds write the same bytes, and every other
target builds the bytes it built before.

Acceptance (step 1): the run above on pulsar through WSL interop; a program
that allots, writes above `here` and types an untouched buffer prints what its
linux-x86-64 build prints; a Windows program that opens a file or requires
src/lib/ffi-abi.f is rejected at build time.

Depends: its children. Windows ARM64 follows x64.
