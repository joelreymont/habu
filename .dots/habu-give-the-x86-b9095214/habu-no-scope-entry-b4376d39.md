---
title: No scope-entry sites in an x86-64 program
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.377455+01:00"
---

Problem: x86-64 always writes 7 scope-entry sites (x86-64/kernel-object.f:124-126) and emits SCOPE-OBJECT, for programs too (:77); arm64 writes none for a program (arm64/kernel-object.f:124-130). Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: an x86-64 program's kernel carries no scope-entry sites, as arm64's carries none. Depends: none. Claim: unassigned.
