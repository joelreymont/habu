---
title: Plan a star in time linear in its triples
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:45:36.016160+01:00"
---

Problem: a star of n triples (tools/sparql-profile.f STAR) still compiles with a quadratic term of about 90 n^2 instructions in planning, beside the linear rest (starl's fit on STARD and STAR, /home/joel/carl-briefs/zen-load/starl-report.txt); its cause: DISTRIBUTE (src/lib/sparql/emit-arms.f) judges every union of a LATE loop against the whole level and relation, O(level items + |r|) per union (/home/joel/carl-briefs/zen-load/np5dplan-out.md). Acceptance: STAR's compile instructions at n = 30, 41, 52 and 63 (one phase of PREDICATE's 11-cycle, which skews a fit over mixed phases) fit a line with no n^2 term above 1 in 10,000 of the total at 63; statements identical; no peak up by more than one 64 KiB chunk; no accepted maximum down. Depends: none. Claim: unassigned.
