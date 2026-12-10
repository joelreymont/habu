---
title: "Lower a nest's compile to linear outside its walks"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:50:28.533536+01:00"
---

Problem: a nest of D OPTIONALs in one frame compiles with about 1,739 D^2 instructions (2,548 with a FILTER per level) though its level walks are linear (/home/joel/carl-briefs/zen-load/nestm-report.txt); the cause is not known. Acceptance: the cause named at path:line; nests of D OPTIONALs, with or without a FILTER per level, fit a line in D with no D^2 term above 1 in 10,000 of the total at the largest D the limits accept; statements identical; no peak up by more than one 64 KiB chunk; no accepted maximum down. Depends: none. Claim: unassigned.
