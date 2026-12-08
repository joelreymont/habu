---
title: Skip the DATA store guard outside DATA
status: closed
priority: 2
issue-type: task
created-at: "2026-11-13T06:03:12.121701+02:00"
closed-at: "2026-12-08T10:02:40.831300+01:00"
close-reason: "stale: no longer applies"
---

Problem: every !, +! and c! enters (PROT-SPAN) (src/habu/habu1.f:5221), 63.6M times per warm engine build; 99.986% exit at once, below DATA-BANDS:LO or at or above HI, so the guard's cost is the call. Acceptance: a design that elides the guard for stores the compiler proves lie outside DATA, or makes the outside test inline; guarded entries measured before and after. Depends: none. Claim: unassigned.
