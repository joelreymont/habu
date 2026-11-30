---
title: "Carry only the target image's imports in a kernel object"
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T10:16:58.868953+01:00"
---

Problem: a kernel object frames both the Mach-O and the ELF import lists (src/habu/kernel-format.f:18-20) though its profile's image reads one. Acceptance: an object carries its image's imports alone; programs keep their bytes. Depends: the PE writer dot.
