---
title: Write the same data bytes on both Linux targets
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T08:12:59.142412+01:00"
---

Problem: an arm64 Linux program's file carries a BUFFER:'s zero storage that an x86-64 one leaves out: a program with one 200000-byte buffer is 458752 bytes on arm64 and 196608 on x86-64, niwad 1048576 and 667648, with the same code and written data; the cause is not yet known. Acceptance: one program's two targets write the same data bytes, no zero storage a run does not need, and each program reads and allots as before. Depends: none. Claim: unassigned.
