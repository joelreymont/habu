---
title: "Mix the checker's content hash before it picks a bucket"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T10:48:24.781114+01:00"
---

Problem: E-CONTENT-HASH (src/core/checker.f:18432) folds each cell into FNV with no final mixing step, unlike E-NODE-HASH (:17712), so a cell's high bits never reach the low bits that pick a CHX bucket: on test/secrets-start-test.f's load (neubau, installed hb 3dc24169, /tmp/carl-tcap on spark) 16,453 entries fill 7,943 of 65,536 buckets where a uniform hash fills about 14,580, and CHX chains average about 2 entries. Acceptance: the same load's CHX entries fill close to the uniform count, with what CHX answers unchanged. Depends: none. Claim: unassigned.
