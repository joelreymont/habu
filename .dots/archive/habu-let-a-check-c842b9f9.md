---
title: "Let a check read crash.f's code area end"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-28T13:23:30.302008+01:00"
closed-at: "2026-12-29T18:06:11.001719+01:00"
---

Problem: the test seam-target fails on master since 2768db03 "Read the code area's end in arm64 machine code": it runs `hb --check` on the host's own seam files with a finished hb, and src/os/linux-aarch64/proc-control.f, an emitter only an engine build loads, reaches src/habu/crash.f through src/habu/rt.f; crash.f takes CODE:END-CELL, private to package CODE, which a finished hb has sealed, so the check stops with E-SEALED-PACKAGE. The x86-64 seams boot.f, kernel.f and fault-frame.f reach boot-x64.f, which takes both offsets, the same way. Acceptance: seam-target checks only other targets' seam files, each stopping first with E-TARGET, and passes; CODE's offsets stay private (Joel 2026-12-24: "arm did not need to export these before"; 2026-12-29: "justify the need"). Depends: none. Claim: unassigned.
