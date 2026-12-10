---
title: Lower execute at its call in T0
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:28:09.471767+01:00"
---

Problem: every execute is a call to habu1.f BEXEC (:2910-2912: BRECORD's bit-63 test, BCALLABLE's cmp and isb, its own LR save, blr), about 15 instructions where a C call through a pointer takes 2; 43,400 executes in a traced filt890 compile cost 669,640 (2.4%), most through the allocator record (/home/joel/carl-briefs/zen-load/arenafast-out.md, 'What T0 would need' J1). T0's OPS-MAP (src/habu/t0.f:2216-2245) has no entry for it. Acceptance: T0 lowers execute at the call site in a linked caller on every target; the traced filt890 table shows execute's cost per call near 6; no compile slower on the corpus profile. Depends: none. Claim: unassigned.
