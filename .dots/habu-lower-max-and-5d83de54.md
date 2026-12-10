---
title: Lower max and min inline in T0
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:28:09.482356+01:00"
---

Problem: max and min are FPRIM calls (src/habu/habu1.f:1609, :1613, :3896), about 6 instructions each where cmp and csel take 2; 25,520 max and 12,651 min calls in a traced filt890 compile, 352 mentions in src/lib outside tests (/home/joel/carl-briefs/zen-load/arenafast-out.md J2). Acceptance: T0 lowers max and min inline on every target; no compile slower on the corpus profile. Depends: none. Claim: unassigned.
