---
title: "Probe a path's sequence step per closure row"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T14:42:57.374387+01:00"
---

Problem: corpus statement pd4-B walks ^a/a from its constant end; its sequence step joins the whole of f.a with itself on each of the walk's 8 iterations (179,950 rows each on the grown corpus fixture, estimated 2.4e12 rows), so its reads grow with the store, while pd4-C's step probes an index for each row of the closure so far. Acceptance: each step of a walk reads its table by index for each row the previous iteration added; pd4-B on the grown fixture reads rows in proportion to its closure, with an equal answer. Depends: habu-compute-a-path-20c6d96c. Claim: unassigned.
