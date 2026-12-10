---
title: Allocate from an arena in a few instructions
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T02:55:50.906341+01:00"
---

Problem: an arena allocation costs about 177 instructions before a byte is handed out (dispatch through the allocator record, out-of-line max/min, span-class search that one load of listed answers, checks a constant settles, the room recomputed per bump); 6.6% of a filt890 compile. Acceptance: a bump of the arena's top costs a few instructions on the traced filt890 table, no compile slower on the corpus profile, no runtime check added. Depends: none. Claim: unassigned.
