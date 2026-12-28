---
title: "Give a store's lock file its name once it is whole"
status: active
priority: 1
issue-type: task
created-at: "2026-12-28T10:18:25.776681+01:00"
---

Problem: ENSURE-LOCK (src/lib/db.f:2814) makes <root>.native-lock empty and syncs the directory, and CHECK-TAG (:2467) then writes its 18-byte tag in place: a power cut between can leave the name and the length without the bytes, on a file system that records a length before its data (ext4 data=writeback; fsync(2) does not rule it out). The store then reads, and every later write is E-PATH for good. Acceptance: whatever a power cut leaves of a new store's first managed write, the next write succeeds; two processes making one store at once hold the lock on one file; a test of the states a power cut can leave shows it. Depends: none. Claim: agent=carl workspace=none, on branch smaller; it closes with the branch on master.
