---
title: Load an end file a concurrent build renames over
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T21:02:59.683941+01:00"
---

Problem: two warm builds of one program in one out root: one stops with E-UNREADABLE-SOURCE "changed while it was read" on the hash-named end file (tools/hb-build-core.f:689 END-WRITE, WRITE-CHANGED :159 writes beside and renames), seen by carl in Zen (/tmp/carl-wave/warm-build.log). Cause unknown: the bytes are the same, so the reader may be judging the path's stamp rather than the bytes it read. Acceptance: concurrent warm builds of one program in one out root all succeed, by a test that fails before the fix. Depends: none. Claim: unassigned.
