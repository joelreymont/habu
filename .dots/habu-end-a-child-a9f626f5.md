---
title: End a child a halted spawn quotation made
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T18:31:52.046834+01:00"
---

Problem (lane jb-haltcapture, 2026-12-20): if a caller's spawn quotation pauses after the child exists but before its pid is recorded, a halt there closes the capture's pipes but cannot kill the child, whose pid was never recorded (src/lib/process.f CAPTURE-ADOPT-SPAWN). Acceptance: a child exists only once its pid is recorded where the halt cleanup reads it, or the spawn quotation cannot pause between the two, with a test that halts there. Depends: the halted-capture fix (qxrlsvnl) landing. Claim: unassigned.
