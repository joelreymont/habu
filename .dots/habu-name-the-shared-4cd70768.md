---
title: Name the shared fixed layout for what it is
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T10:16:58.857667+01:00"
---

Problem: package LINUX-LAYOUT in src/os/linux/layout.f holds the fixed DATA and image addresses linux-aarch64, linux-x86-64 and windows-x86-64 all read, so its name and path become false once Windows loads it. Acceptance: one package and path that name no OS; no reader changes value. Depends: the OS-seam dot.
