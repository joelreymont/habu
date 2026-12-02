---
title: State the path in every E-FS-STAT rejection
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T12:17:11.518864+01:00"
---

Problem: E-FS-STAT thrown bare shows only its declared text ("a path's status could not be read or it names no regular file"), never the path, the cause or the kind found, so the reader cannot tell which file failed or why: src/lib/fs.f STAT-MODE, FILE-SIZE, FILE-META and WALK-TYPE; src/lib/fs-mutate.f LSTAT-AT?, PARENT-REAL's realpath failure and ATOMIC-TARGET's two throws; src/lib/fs-identity.f STAT-EXISTS?, STAT-INSPECTED? and LOOKUP-IDENTITY's callers. OPEN-SIZED's STAT-STOP and IRREGULAR-STOP (fs.f) already state them. Acceptance: each of these throws states the path and either the host's reason or the kind found, shown by a test per word family that reads the rejection's text. Depends: none. Claim: unassigned.
