---
title: Name the windows-x86-64 target
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T10:16:58.466325+01:00"
---

Problem: the target name is rejected, its core is unsupported and no boot rows load for it; shared files pick x86-64 forms by an OS-and-arch predicate. Acceptance: --target windows-x86-64 resolves and the build stops at a named rejection; instruction-set choices test an arch predicate; every target selector in the files a Windows build loads handles Windows explicitly. Depends: none.
