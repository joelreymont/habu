---
title: "Age an arena's records and actions by place"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:28:09.505741+01:00"
---

Problem: a record or action made in a CUT's action is born at the floor but may lie above a later mark, so a CUT to that mark keeps it linked while zeroing its bytes (src/lib/arena.f NEW-KEPT, ALLOC-DISPOSE, NOTE-RUN; /home/joel/carl-briefs/zen-load/cutact-report.txt F0, cutact2-report.txt). Acceptance: born is the top before its bump; a CUT unlinks what it zeroes, for records and actions; tests fail before and pass after; no corpus case slower past 1 in 10,000. Depends: none. Claim: unassigned.
