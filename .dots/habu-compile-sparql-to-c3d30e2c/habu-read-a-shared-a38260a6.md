---
title: Read a shared rows function only for a shared scan
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T10:13:58.991864+01:00"
---

Problem: BRANCHES (src/lib/sparql/emit-union.f:301) makes a run read its rows F wherever ROWS-SHARED? (:283) finds another live record giving F, before ONE-SCAN? (emit-branch-aggregate.f:232) decides which leaves share a scan, so a leaf can read F alone and pay F's per-row select-list lookups where its from would join: Zen's ?p count with direct sharing fact's F went 209 -> 394 ms (direct leaf a serial scan of F, a label SubPlan per row). Acceptance: a leaf reads F only where it shares F's scan with another leaf; Zen's ?p count on sized-a with direct sharing F at or below its time reading from; every-triple count still one scan. Depends: none. Claim: unassigned.
