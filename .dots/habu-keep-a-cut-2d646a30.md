---
title: "Keep a cut's floor at its mark"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:20:28.273467+01:00"
---

Problem: src/lib/arena.f CUT (:939-954) writes its mark to the floor before SETTLE runs the epoch's actions; an action that CUTs to a later mark x writes x there after, so the outer CUT to n leaves the floor at x above the top at n, against the header's 'its floor names it' (:34-52; /home/joel/carl-briefs/zen-load/cutact-report.txt, out of scope 2). Acceptance: after a CUT, the floor is its mark whatever its actions cut; a test in src/lib/arena-test.f fails before and passes after; no corpus case slower past 1 in 10,000. Depends: none. Claim: unassigned.
