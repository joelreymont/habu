---
title: Serve arena requests without failed span probes
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T04:54:36.166794+01:00"
---

Problem: PLACE -> FROM-SPANS -> SERVING (src/lib/arena.f ~:465-482) checks only the first span of each listed size class, so most attempts fail and a request costs about 270 instructions more than BUMP's fast path (star60: 167 such requests; /home/joel/carl-briefs/zen-load/sizehunt-report.txt). Acceptance: a request a listed span can hold is served without failed probes, or the arena takes no such path; no corpus case slower; no peak up. Depends: none.
