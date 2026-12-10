---
title: "Find a symbol's defer entry by its own head"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T19:58:20.464141+01:00"
---

Problem: src/core/checker.f DFER-FIND-SYM walks the whole defer table newest first, so a lookup costs the number of defers (45 in the Zen load, unbounded in general). Acceptance: a defer lookup costs the same whatever the number of defers, as NRX gives controls. Depends: none. Claim: unassigned.
