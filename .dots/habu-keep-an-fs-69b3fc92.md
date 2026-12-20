---
title: Keep an FS read whole when its allocator calls FS
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:58:17.830821+01:00"
---

Found by SWAI lane journal (2026-12-20): FS words share the IO-FD cell, so an allocator callback that calls an FS word (FS:APPEND-FILE) while FS:READ-GROWING+/READ-FILE+ is growing its vector takes over IO-FD and the read fails with EBADF (throw -2105 'Bad file descriptor (errno 9)'). Reproducer: a VEC whose allocator's resize appends a line to the file being read with FS:APPEND-FILE (swai launch-test.f GROWN-JOURNAL's first version; the landed test writes through OS-FILE instead). Make an FS read independent of FS calls made inside it, or state the limit in fs.f's contract.
