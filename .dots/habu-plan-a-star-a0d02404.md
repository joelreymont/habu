---
title: Plan a star in time linear in its triples
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:45:36.016160+01:00"
---

Problem: a star of n triples (tools/sparql-profile.f STAR) still compiles with a quadratic term of about 90 n^2 instructions in planning, beside the linear rest (starl's fit on STARD and STAR, /home/joel/carl-briefs/zen-load/starl-report.txt); its cause is not known. Acceptance: STAR's compile instructions at n = 30, 60 and the largest n the limits accept fit a line with no n^2 term above 1 in 10,000 of the total; statements identical; no peak up by more than one 64 KiB chunk; no accepted maximum down. Depends: none. Claim: unassigned.
