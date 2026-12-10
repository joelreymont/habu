---
title: Size a T0 frame to the slots it reads
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:56:24.909643+01:00"
---

Problem: src/habu/t0-place.f CUT-UNREAD sizes the frame to the highest slot read, so unread lower slots stay: LT1 above, which reads only slot 2, gets a 0x20 frame. Acceptance: a frame holds only the slots a load reads, on every target. Depends: none. Claim: unassigned.
