---
title: "Walk a nest of groups' reads once per fold"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T16:44:51.669215+01:00"
---

Problem: inside one frame the reads analysis keeps two records (src/lib/sparql/emit-reads.f KEEP-LOWER, LOWER-NEEDED; ended by LOWER-POPPED in emit-plan.f) holding at most two boundaries, so a nest of D child groups whose every level binds after its child (a BIND, NEEDED from LATER-READS in src/lib/sparql/emit-alias.f) walks D^2/4 + D levels (/home/joel/carl-briefs/zen-load/nestm-report.txt). Per-level records were rejected for memory (/home/joel/carl-briefs/zen-load/rwdesign-out.md choice 1c). Acceptance: a nest of D child groups in one frame scans in time linear in D; statements identical; no peak up by more than one 64 KiB chunk; no accepted maximum down. Depends: none.
