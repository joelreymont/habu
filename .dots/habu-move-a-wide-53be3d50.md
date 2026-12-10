---
title: Move a wide value without shifting the stack
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:50:28.542308+01:00"
---

Problem: src/habu/t0.f DO-FETCH and DO-STORE move a value of w cells with an address copy per cell and, for a fetch, a shift of every cell over the address: 7 instructions a place on the 27-place item record, so one u16 field adds 7 to every item copy (uni240 +3,360, /home/joel/carl-briefs/zen-load/rcopy1-report.txt). Acceptance: a whole-record fetch or store reads its address once and moves no cell under another; a u16 field adds at most a load and a store to a copy; statements identical; no corpus case slower past 1 in 10,000. Depends: none. Claim: unassigned.
