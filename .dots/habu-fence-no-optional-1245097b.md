---
title: Fence no union OPTIONAL probed per row
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T06:03:19.429892+01:00"
---

Problem: an OPTIONAL holding a union past WIDEST-WINDOW is fenced (emit-fold.f FENCED-OPTIONAL?), and inside the fence's CROSS JOIN LATERAL PostgreSQL probes each arm once per outer row. Hunt fapart's ya6 on uf10 (/tmp/carl-fapart/bc on spark) reads 2,000 + 18,622 index fetches in 369 ms fenced against 14,228 + 15 in 216 ms joined at its level, equal answers; ya3 reads equal rows either way. Acceptance: an OPTIONAL holding a union past WIDEST-WINDOW reads (xs.sh exact counts, uf10) no more rows fenced than joined at its level, or it joins its level; answers equal; union families' plan memory not above master's. Depends: none.
