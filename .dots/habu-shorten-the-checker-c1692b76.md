---
title: "Shorten the checker's row-variable chains"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:43:13.408814+01:00"
---

Problem: loading src/lib/unicode/decompose-data.f, RV-NEXT?, RV@, ISROW and R-RES take about 19% of the checker's self time, about 5.6 RV-NEXT? calls per R-RES: row variables resolve through chains about 4 links long that nothing shortens. Acceptance: the chains' cause found and R-RES's walk shortened at it, the checker's verdicts and texts unchanged, decompose-data.f's load CPU measured before and after. Depends: none. Claim: unassigned.
