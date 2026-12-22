---
title: "State a cross-build's rejected cleanup and every failed removal"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T16:27:48.417014+01:00"
---

Problem (cross-build fold-ins, 2026-12-22): when a top-level cleanup's removals are rejected at a cross-build (FS:CLEANUP+ on Windows), the build exits 85 (uncaught E-FAILED) with no record stating it, not 70 as a rejection does; inferred, not verified: CLEANUP-AT-EXIT swallows the status, SPACE-EXIT returns 0 and SENT-CK (src/habu/linker.f ~5260) throws E-FAILED. And in src/lib/fs-mutate.f CLEANUP-REMOVE-ALL, an older removal's errno failure beside a newer exit status is never stated. Acceptance: such a build exits 70 with every record placed, each failed removal stated once, tests pin both (LEFT-CASE and EXIT-CASE assert the exit code). Depends: the cross-build top-level stack (jb-xfs-int) landing. Claim: unassigned.
