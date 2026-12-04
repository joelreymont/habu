---
title: "Make >r and r> as fast as locals"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T13:35:56.000288+01:00"
---

Problem: >r and r> load and store the return-stack depth at [x20,#1384] on each transfer (TOR/RFROM, src/habu/t0-arm64.f:621-633), so the recurrence acc = acc*x + c written with >r/r> runs in 1022-1035 ms against 257-261 ms with locals and C's 258-262 (Maki lane/fgap-report.md, second observation; dump hb-dump-recurrence.txt in /tmp/tim-van/fgap). Acceptance: the cause of the 4x named and fixed in the code generator; the >r/r> form within 10% of the locals form on the same bench; Habu's suite passes. Depends: none. Claim: unassigned.
