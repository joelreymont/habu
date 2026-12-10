---
title: "Bring back the peak a lent region raised"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:58:35.087016+01:00"
---

Problem: the peak of framed union 505 in emit-test.f is 64 KiB above its peak at bc1a7dd7, the parent of 14e2cf8e (a lent region's side bytes kept in its block). Acceptance: its peak at 196,608 or below, the chain's 64 KiB given back (the other 16 KiB is the arena rounding one live vector to its 16 KiB granules, /home/joel/carl-briefs/zen-load/regiondesign-out.md), no other heavy family's peak rising, statements unchanged. Depends: none.
