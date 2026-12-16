---
title: "Fuse the linear walks a step's lineage repeats"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T22:26:27.158065+01:00"
---

Problem: after STEP-LINEAGE's ROW-MEET (src/core/checker.f), LIN-DELTA-ABOVE walks with LIN-ROW-ABOVE twice over the pushes ROW-MEET just walked, with no bind between (at most about 0.3% of the Zen load, master d668a98a). Acceptance: one walk answers what the three need; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
