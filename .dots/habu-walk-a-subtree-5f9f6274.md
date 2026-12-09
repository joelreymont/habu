---
title: "Walk a nest of groups' reads once per fold"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T16:44:51.669215+01:00"
---

Problem: inside one frame the reads analysis keeps two records (src/lib/sparql/emit-reads.f KEEP-LOWER, LOWER-NEEDED; ended by LOWER-POPPED in emit-plan.f) holding at most two boundaries, so a nest of D child groups (an OPTIONAL in an OPTIONAL ...) does about D/2 walks of up to D levels (q347: one walk again, /home/joel/carl-briefs/zen-load/rm1-report.txt). Per-level records were rejected for memory (/home/joel/carl-briefs/zen-load/rwdesign-out.md choice 1c). Acceptance: a nest of D child groups in one frame scans in time linear in D; statements identical; no peak up by more than one 64 KiB chunk; no accepted maximum down. Depends: habu-mark-the-select-938f5751.
