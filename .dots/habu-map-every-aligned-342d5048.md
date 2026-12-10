---
title: Map every aligned chunk at its hint
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:37:46.208214+01:00"
---

Problem: src/lib/memory.f ALLOC-ALIGNED's hinted map misses 74 of 256 times in a corpus profile: 71 of the misses hit Habu's own page maps that bypass the hinted path (the checker arena, a task's mark room, a unit's code reservation), 2 libc's for libpq; 58 follow a miss, whose fallback lands at the top of a hole the next hint then points into (/home/joel/carl-briefs/zen-load/mmap4-report.txt). Acceptance: the cause of each miss named; aligned maps realign only where the address space below has no room; corpus profile no case slower past 1 in 10,000. Depends: none. Claim: unassigned.
