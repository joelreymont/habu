---
title: Map every aligned chunk at its hint
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:37:46.208214+01:00"
---

Problem: src/lib/memory.f ALLOC-ALIGNED's hinted map misses 74 of 256 times in a corpus profile: a 128K page-granular map made at load time sits in the hint range, so the kernel answers elsewhere and the chunk is realigned as before (/home/joel/carl-briefs/zen-load/mmap3-report.txt). Acceptance: the cause of each miss named; aligned maps realign only where the address space below has no room; corpus profile no case slower past 1 in 10,000. Depends: none. Claim: unassigned.
