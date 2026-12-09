---
title: "Give a quotation's RECURSE a throw edge"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:18:09.111621+01:00"
---

Problem: CF-RECURSE and CF-RECURSE-EFF (src/core/checker.f) push no throw edge, so a literal holding a recursive call says it cannot throw; a catch of it reads a stale cell, accepted then E-MEMORY-FAULT (master too). Acceptance: such a read is rejected E-STALE-READ; a catch-stale-suite case. Depends: none. Claim: unassigned.
