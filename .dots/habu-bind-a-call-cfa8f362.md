---
title: "Bind a call's record without looking its name up again"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T14:12:19.226484+01:00"
---

Problem: CK-REC-BIND (src/core/checker.f near :22987) folds, hashes and compares the token's name again (HIDX-FOLD-KEY near :16513, SYM-MATCH? near :16424; SYM-FIND-IN 1.0% and SYM-MATCH? 1.0% self, 507,128 SYM-FIND-IN calls) for a record the scope search already found (Zen load profile on master d1220161, /tmp/jb-zenprof). Acceptance: the record the search found reaches the bind with no second lookup; the 9351 programs identical; the Zen load's instructions lower and cycles no higher. Depends: none.
