---
title: Give back task pages without unmapping them
status: closed
priority: 2
issue-type: task
created-at: "2026-12-26T22:45:01.005347+01:00"
closed-at: "2026-12-29T20:15:19.948957+01:00"
---

Problem: OS-TASK:REMAP (src/lib/os-task/posix.f:206) gives back a task's stack and region pages by an mmap MAP_FIXED over them; on Linux before 6.12 that mmap can fail after unmapping, and the failure path's RELEASE-GUARDED (posix.f:437-440) or REGION-UNMAP (task.f:1045-1048) then unmaps whatever another thread mapped in the gap; it also costs about 10-20 us of kernel time per task release (3,700 tasks: sys 0.17-0.19 s on master, 0.21-0.23 s with stack pages given back; task stack review, 2026-12-26). Acceptance: on Linux the pages are given back with madvise MADV_DONTNEED, which never unmaps, so no release has a path that unmaps; kernel time per release measured below today's. Depends: the heap madvise primitive (jb-zerotail commit 1) and the pooled task stack change (nnpwwuww) landing. Claim: unassigned.
