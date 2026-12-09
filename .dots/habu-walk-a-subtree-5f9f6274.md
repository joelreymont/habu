---
title: "Walk a subtree's reads once per fold"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T16:44:51.669215+01:00"
---

Problem: the reads analysis still walks subtrees again in nests: two kept records (src/lib/sparql/emit-reads.f KEEP-LOWER ~:597, LOWER-NEEDED ~:632; ended by LOWER-POPPED in emit-plan.f) hold at most two boundaries, so a nest of D child groups does about D/2 walks of up to D levels, and a sub-SELECT's or an EXISTS's walks replace both records, so the next fold walks from level 0 (/home/joel/carl-briefs/zen-load/rwrv-report.txt F1). Per-level records were rejected for memory (/home/joel/carl-briefs/zen-load/rwdesign-out.md choice 1c). NODE-PARTS counts on q1388, q1274 and q347 are to be remeasured on the current code. Acceptance: a node's reads are computed once per fold level and reused; statements identical; no peak up; no accepted maximum down. Depends: habu-mark-the-select-938f5751.
