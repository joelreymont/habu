---
title: "Close a reaper's write end in a forked child"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-20T18:20:08.375632+01:00"
closed-at: "2027-01-02T11:48:06.958036+01:00"
---

Problem (norbert's reaper review, finding 4, 2026-12-20): a child forked without exec (PROC-FORK:RAW or CHECKED, or core fork) copies every descriptor (src/lib/process.f:15-18) and FORK-CHILD's resets close no reaper's write end (src/lib/process-fork.f:27-32), so while that child lives a dead program's reaper never reads end of file and never walks its group, against CMD:REAPED's and the reaper's contract. Today only tests and fixtures fork; no reaper user does. Acceptance: a forked child holds no live reaper's write end (FORK-CHILD closes them; the program knows its live reapers' write ends without a registry another task must maintain: design first), with a test that fails without it; then CMD:REAPED's and process-reaper.f's comments drop the caveat. Depends: none. Claim: unassigned.
