---
title: Share the per-task rejection text of PG and COM
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T00:20:46.189663+01:00"
---

Problem: src/lib/com.f TEXT-DISPOSE, TEXT-REGISTER and TEXT-OPEN copy src/lib/pg.f REJECTED-DISPOSE, REJECTED-REGISTER and REJECTED-OPEN line for line: two mechanisms for one per-task text released at task end. Acceptance: one shared word set both call; pg and com tests pass. Depends: none. Claim: unassigned.
