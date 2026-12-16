---
title: "Build a definition's signature effect once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T19:18:05.127120+01:00"
---

Problem: E-BUILD-AS (src/core/checker.f) is 4.67% of the Zen load (47,125 calls, about 14,780 instructions each; master d668a98a, /tmp/jb-prof26/out2): in 16,476 of 17,979 definitions PUBLISH-BODY stores exactly the content SIG-EFF-CACHE! built, and in 5,370 SIG-EFF-DROP rewound the first build so the publish built it again; 92.6% of the nodes it interns are already stored. Acceptance: a definition builds its signature record before the body only when a RECURSE could read it, and otherwise only once, at publish; exact (the 9351 programs identical); the Zen load's instructions lower, cycles and peak memory no higher; warm = cold. Depends: none.
