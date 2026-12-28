---
title: "Hand the store's writer over in order"
status: open
priority: 3
issue-type: task
created-at: "2026-12-28T11:45:40.292024+01:00"
---

Problem: two processes that write one store overtake each other: a commit's end wakes the waiter, but the process that just committed takes the file lock again first (STABLE-LOCK tries without waiting, then AWAIT-LOCK, src/lib/db.f). bash /tmp/carl-wave/lockorder/flock.sh 25: 20 of 109 and 40 of 93 updates overtaken, by up to 10 commits; two tasks of one process: none; two processes that hold a second lock while they queue: none. Zen's served store is written by one process, so nothing it runs meets it. Acceptance: the same run shows no update overtaken by a process that asked later; a write with nobody waiting costs no more; the machine that changes has its spec checked by TLC. Depends: none. Claim: unassigned.
