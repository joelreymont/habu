---
title: "Bound a REPLACE's compile with captures"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T14:46:38.155172+01:00"
---

Problem: where a REPLACE's replacement names a group, PostgreSQL compiles an NFA per subexpression node (nfatree, regcomp.c:2352-2384), so the compile's time is the sum of the nodes' arcs, which regex_operand's arc bound counts once: 9 nested captures around A 20,303 took 41 ms against 7 ms without (measured); about 247 nested captures around a pattern at the bound would take seconds (inferred). Acceptance: such a REPLACE is rejected where the nodes' summed arcs pass the arc bound, measured at the bound within the plain compile's time. Depends: habu-bound-a-regex-58eaeda3.
