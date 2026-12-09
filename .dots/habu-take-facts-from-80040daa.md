---
title: "Take facts from a typed quotation's row when it runs"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:18:09.125156+01:00"
---

Problem: running a quotation known only by type ([ R -- R ]) strips facts from its own window only (RSEXEC, RSFINALLY), and a literal or tick that forwards such a quotation over its base row, or a callee's quotation input over its input row's tail (EFF-APPLY), leaves the row's cells their facts; accepted then E-MEMORY-FAULT (master too). Acceptance: each shape rejected E-STALE-READ; catch-stale-suite cases. Depends: none. Claim: unassigned.
