---
title: Plan a star in time linear in its triples
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:45:36.016160+01:00"
---

Problem: a star of n triples (tools/sparql-profile.f STAR) still compiles with a quadratic term of about 90 n^2 instructions in planning, beside the linear rest (starl's fit on STARD and STAR, /home/joel/carl-briefs/zen-load/starl-report.txt); its cause: DISTRIBUTE (src/lib/sparql/emit-arms.f) judges every union of a LATE loop against the whole level and relation, O(level items + |r|) per union (/home/joel/carl-briefs/zen-load/np5dplan-out.md). Acceptance: across STAR at n = 30, 41, 52 and 63 (one phase of PREDICATE's 11-cycle), no word's exclusive compile instructions have a second difference that is equal at 30-41-52 and 41-52-63 (a polynomial term, not a layout shift) and sums past 1 in 10,000 of the total at 63; per-word counts by np5f's single-step tracer (/home/joel/carl-briefs/zen-load/np5f-report.txt); statements identical; no peak up by more than one 64 KiB chunk; no accepted maximum down. Depends: none. Claim: unassigned.
