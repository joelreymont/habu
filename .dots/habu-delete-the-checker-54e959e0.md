---
title: "Delete the checker's unread storage fields"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T13:02:02.805531+01:00"
---

Problem: src/core/checker.f writes ER.STORAGE-OFF, ER.STORAGE-N and ER.STORAGE-KIND (:12592-12593, CHECKER-STORAGE-BIND :17888-17895, CHECKER-STORAGE-DEFER :17900-17907, called from src/core/layout-buffer.f:583) and nothing reads them. Acceptance: the fields, their offsets and constants and the writes are gone, the engine builds to a fixpoint and the storage tests pass. Depends: habu-an-elem-access-d6129a5b. Claim: unassigned.
