---
title: Package the x86-64 seam
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.225202+01:00"
---

Problem: the x86-64 seam's sys.f and proc-{watch,control}.f define global words with no package, so load order is written in comments (boot-x64.f:5-7, rt.f:5-7), where arm64's seams are package SYSCALL and ENGINE-EMIT. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: the x86-64 seam files are packages as arm64's are; no comment states a load order the packages now give. Depends: none. Claim: unassigned.
