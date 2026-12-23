---
title: Read cgroup and procfs files whatever their size
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T20:23:50.714084+01:00"
closed-at: "2026-12-23T20:30:25.000000+01:00"
close-reason: "Read cgroup and procfs files whatever their size"
---

Problem: src/lib/os-memory.f reads each cgroup memory file and /proc/self/cgroup into 16 KiB (FILE-CAP, SELF-CAP, :235-236) and treats a larger one as unreadable, which silently drops that cgroup's limit or headroom: a wrong answer from a cap Habu set itself; its test (os-memory-test.f:242, :248, :327) and db-serve-test.f (/proc/self/maps :428, /proc/locks :1712, 256 KiB) read procfs into fixed buffers too, so a host with more locks or mappings than that misreads (found by the meminfo lane). Acceptance: each reads the whole file whatever its size, as /proc/meminfo is read since 11ccdb56 (FS:READ-FILE+); FILE-CAP and SELF-CAP are gone; os-memory and db-serve suites pass. Depends: none. Claim: unassigned.
