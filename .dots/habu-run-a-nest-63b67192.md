---
title: Run a nest of property-path EXISTS in bounded time
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T09:49:39.176346+01:00"
---

Problem: a nest of FILTER EXISTS levels each holding a property path (compiled as EXISTS (WITH RECURSIVE ...)), on nest69's store and data (/home/joel/carl-briefs/zen-load/nest69/, 5,999 rows), executes in 630 ms at depth 4 and past 60 s at depth 8, with or without a fence on its unions (/home/joel/carl-briefs/zen-load/nestsp-handoff.md, form c2; lp, lp1 and lpz in /tmp/carl-pph/q). Each level runs once per outer row, and a walk seeded from a set carries each seed with every end it reaches: in the nest rewritten as joins the keyed walk holds 3,764,018 rows and takes 23.7 of 26.2 s (/tmp/carl-pph/plans/sj-lp1-2.txt). Acceptance: depth 8 of c2, lp, lp1 and lpz runs in under 1 s on that data with answers equal to master's at depth 4; no Zen corpus statement slower. Depends: none.
