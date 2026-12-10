---
title: Name the path in every atomic step failure
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T20:33:06.792927+01:00"
---

Problem: after habu-say-what-an-95f40e0a, other atomic-write failures still throw bare, with no path or reason: ATOMIC-UNLINK (reached by ATOMIC-CREATE-PRIVATE), the ATOMIC-* steps of the group and staged writes, and the E-FS-CAPACITY rejections of ATOMIC-TARGET and PARENT-REAL (src/lib/fs-mutate.f) (atomic-text lane, 2026-12-10). Acceptance: each names its path and, where the system gave one, its reason, through STEP-STOP or the package's existing text mechanism; a case per kind shows it. Depends: habu-say-what-an-95f40e0a. Claim: unassigned.
