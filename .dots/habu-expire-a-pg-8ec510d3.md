---
title: "Expire a pg wait's deadline before taking its event"
status: open
priority: 2
issue-type: task
created-at: "2026-11-29T05:49:34.106565+01:00"
---

Problem: src/lib/pg-test.f F702 (one bound covers every wait of an operation) fails under load: a wait that returns past its deadline with the descriptor ready completes the statement instead of raising E-DEADLINE (hypothesis: src/lib/aio.f WAIT-PASS takes events before EXPIRE). Acceptance: the cause is shown by a reproducer that needs no machine load, and F702 passes with the process stopped across its deadline. Depends: none. Claim: unassigned.
