---
title: Plan a star in time linear in its triples
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:45:36.016160+01:00"
---

Problem: a star of n triples (tools/sparql-profile.f STAR) may still compile with a polynomial term now that a LATE loop judges each union by its loop reads and carries the last union's width: compile instructions at n = 30, 41, 52, 63 are 7,540,822, 10,381,438, 13,057,647 and 15,740,182 (/home/joel/carl-briefs/zen-load/np5eb-report.txt item 7), whose second differences (-164,407, +6,326) are not those of a quadratic; no per-word count was taken. Acceptance: across STAR at n = 30, 41, 52 and 63 (one phase of PREDICATE's 11-cycle), no word's exclusive compile instructions have a second difference that is equal at 30-41-52 and 41-52-63 (a polynomial term, not a layout shift) and sums past 1 in 10,000 of the total at 63; per-word counts by np5f's single-step tracer (/home/joel/carl-briefs/zen-load/np5f-report.txt); statements identical; no peak up by more than one 64 KiB chunk; no accepted maximum down. Depends: none. Claim: unassigned.
