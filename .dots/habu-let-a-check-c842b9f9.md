---
title: Let a check read crash.f's code area end
status: open
priority: 2
issue-type: task
created-at: "2026-12-28T13:23:30.302008+01:00"
---

Problem: the test seam-target fails on master since 2768db03 "Read the code area's end in arm64 machine code": src/habu/crash.f exports CODE:END-CELL, private to package CODE, which a finished hb has sealed, so `bin/hb --check src/os/linux-aarch64/proc-control.f` (reached through src/habu/rt.f) stops with E-SEALED-PACKAGE. An engine build does not, since it certifies its own sources before the seal. The other header cells crash.f reads are public constants of src/habu/layout.f; CODE's two are private in src/habu/code.f and taken by EXPORT in data-claims.f, profiler.f, boot-x64.f, src/arch/arm64/boot.f and habu1.f as well. Acceptance: seam-target passes, with the cell read where a checked file may read it and no second constant for the same offset. Depends: none. Claim: unassigned.
