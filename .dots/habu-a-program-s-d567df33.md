---
title: "A program's definer and a top-level create take their cell room first"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T09:32:38.541647+01:00"
---

Problem: after the cell-room change (cell-mark-room, BOOT-private, src/habu/prims.f:470) only engine and library definers take their cells' room before create; a program's own definer cannot, docs/forth-card.md:531-532 still teaches 'create R n SCRATCH-ALLOT', and about 70 top-level 'create R n SCRATCH-ALLOT' statements in src/ leave R over raw storage when the address table cannot grow. Acceptance: one public way for any definer or top-level declaration to take its room before create, the card teaching it, and the src/ statements using it; a failed grow leaves no name. Depends: the cell-room commits landed (habu-leave-no-name-2a93a127). Claim: unassigned.
