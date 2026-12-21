---
title: "Name each DB E-PATH's issue and refuse an unwritable store at open"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T18:01:31.430829+01:00"
---

Problem: a store whose shadow pair exists without <root>.native-lock fails only at its first write with a bare E-PATH (ENSURE-LOCK, generated from lean-habu StableWriter.lean ensureLock); E-PATH's one text also stands for CHECK-TAG's wrong lock file and other path checks (carl, /tmp/carl-lockmsg/jerry-request.md, reproducer repro.sh). Acceptance: each E-PATH states its issue through REASON (for this one: the pair file found, the missing lock file, the fix), the check runs at open, the guard stays; changed in StableWriter.lean and regenerated. Depends: none. Claim: unassigned.
