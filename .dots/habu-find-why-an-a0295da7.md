---
title: Find why an empty VALUES compile peaks nine times higher
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:49:36.585648+01:00"
---

Problem: in src/lib/sparql/emit-test.f's "256 role graphs" family, k=0 (an empty VALUES ?g { }) peaks at 589,824 bytes against 65,536 at k=1, on every run (installed engine, master 5f4df42e). Cause unknown. Acceptance: the cause is named and fixed where it lies; the k=0 compile peaks no higher than k=1's; every emit-test compile's SQL unchanged; no heavy family's peak rises. Depends: none. Claim: unassigned.
