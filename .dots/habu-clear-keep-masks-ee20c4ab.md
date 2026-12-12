---
title: Clear keep masks without re-walking the row per term
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T09:06:23.298522+01:00"
---

Problem: on Zen's and Tender's loads (/tmp/jb-real), WALK-FACTS (src/core/check-walk.f:1711) -> XEDGES-MASK (src/core/checker.f:11606) takes 7.1, 13.0 and 10.5% of user cycles (Zen, tender, tenderd) and 41-53% of term-resolution self time: XM-CLEAR-TERM (:10683) re-walks the row through XO-TAKE/XO-MATCH (:10635/:10656) for every base term (up to 48) and every popped cell, quadratic in a definition's stack depth. Acceptance: row offsets computed once per base; the three loads' instructions (perf stat) fall by about XEDGES-MASK's share; every verdict and message unchanged on the 9351 checker programs; the nine checker suites pass. Depends: none.
