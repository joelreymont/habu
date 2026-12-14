---
title: Find why the cast walks repeat within a step
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T20:37:34.451615+01:00"
---

Problem: CAST-INTRO* and CAST-MAY-LINEAR* are the top callers of R-RES and E-RES in one Zen trace window (29% of R-RES and 84% of E-RES there) at a 99% repeat within a step; they are reached from TV-HOLD! > STORED-TERM-HIT (src/core/checker.f, find by name) and from the cast check sequence (src/core/check-walk.f near :1417-1465); with CAST-SEEN? about 2.3% self in that window. Why the same terms are walked again within a step is not known. Measured on the Zen load (/tmp/jb-real6m/out; zen.trace9). Acceptance: the cause found with exact call counts by caller chain on the Zen load, and fixed at the cause if local; the Zen load's instructions fall; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
