---
title: "Keep a collection request when a writer's wait takes the collector's wake"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T08:30:34.398346+01:00"
---

Problem: in scheduled mode (START-GC-WITH) db.f GC-WORK treats a TASK:WAKE as a message: it sets collect from WAIT-MS's answer, so when the maintenance callback's write waits for the writer turn (WITH-TURN, AWAIT's TASK:WAIT) behind a writer whose GC-SIGNAL wakes the collector, the turn's wait takes that hint as a stray and the requested collection waits for the next day boundary or threshold crossing (rv-dbturncode3-report.md, finding 3, in Maki's tim/.out/lane). TASK:WAIT's doc says a caller re-checks its own state after every WAIT. No caller reaches it until Zen moves onto DB (zen-use-habu-s-9d00200a). Acceptance: GC-SIGNAL records a collection-due flag in the database record before its wake and GC-WORK reads and clears it, a test fails without it. Depends: Habu change uumzpplx (the writer turn). Claim: tim (Maki lead).
