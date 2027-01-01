---
title: Check a store sooner after a restart
status: open
priority: 3
issue-type: task
created-at: "2027-01-01T16:36:54.209310+01:00"
---

Problem: a process's first walk of its store comes a quarter of the recorded count after it (NEXT-GC-CHECK in WALK-DUE?, src/lib/db.f), so a store may reach about 1.5 times its live pages before the first copy after a restart, where a running one starts a copy at 1.25 at most; and a pass that found no disk room records the count all the same (RECLAIM-CURRENT, result -2), so a restart after the disk was freed waits that quarter too. Acceptance: the first walk after a start comes a twentieth after the record, and a pass that found no room records nothing; lean-habu's GcPolicy.nextCheck, which pins both, is followed first. Depends: none. Claim: unassigned.
