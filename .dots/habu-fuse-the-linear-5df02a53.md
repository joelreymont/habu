---
title: "Count a type's linear values only where it may hold one"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T22:26:27.158065+01:00"
---

Problem: LIN-TYPE-COUNT (src/core/checker.f), run for each push LIN-ROW-ABOVE and ROW-MEET walk, costs about 164 instructions a push and 113M instructions on the Zen load (0.8%, master 74ffea22), while only 10,533 of 813,264 pushes counted hold a linear value (1.3%). Fusing LIN-DELTA-ABOVE's walks into ROW-MEET was built and measured against (+3.0M and +12.2M instructions). Acceptance: a type that cannot hold a linear value answers 0 in a few instructions, known without a walk where possible; the 9351 programs identical; the Zen load's instructions lower and cycles no higher. Depends: none.
