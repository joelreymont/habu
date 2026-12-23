---
title: Check primitive completeness in every kernel
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.394305+01:00"
---

Problem: arm64 calls ENGINE-PRIMS:COMPLETE inside the primitive sections for every kernel (habu2.f:2442); x86-64 only for an engine (x86-64/kernel-object.f:78), and Windows' PRIMS-COMPLETE (windows rows.f:1910) is empty. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: every kernel of every arch and OS checks primitive completeness inside its builder. Depends: none. Claim: unassigned.
