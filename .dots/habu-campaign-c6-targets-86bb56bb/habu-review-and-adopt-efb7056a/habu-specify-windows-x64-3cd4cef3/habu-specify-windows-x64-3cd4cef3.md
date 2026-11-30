---
title: Run the apps on Windows x64
status: open
priority: 2
issue-type: task
created-at: "2026-10-03T22:32:29.013488+03:00"
---

Goal: the apps (Zen, Tender, Maki, niwa, dots, kiba, zzusage) run on Windows
x64 as they do on linux-x86-64. A windows-x86-64 program builds and prints;
it does not yet see its arguments, open files, start processes or use the
network.

Acceptance: each app built with `--target windows-x86-64` passes its own
tests on Windows.

Depends: habu-give-a-windows-e2e73490, habu-find-windows-env-f6d585c2,
habu-give-windows-programs-79eb2fc1, habu-give-windows-programs-5101b498.
Windows ARM64 follows x64.
