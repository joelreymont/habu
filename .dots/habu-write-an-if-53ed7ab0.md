---
title: Write an IF over EXISTS as native text
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T09:48:49.674804+01:00"
---

Problem: an IF whose test calls EXISTS is never native text: an EXISTS call's form has FORM-SPREAD -2 (src/lib/sparql/emit-expression.f NODE-FORM), ONE-OF passes -2 to the IF and CHOICE-FORM exits on it, so CONCAT(?o, IF(EXISTS{...}, ?o, "")) compiles to the generic sparql.concat and sparql.equal: about 535 ms of backend CPU per 100,000 rows against about 17 ms for the native shapes of an EXISTS's text (neubau, work_mem 4MB). Acceptance: such an IF is written as native text where its branches are, each EXISTS evaluated once per row, answers unchanged, compile memory within 1 MiB. Depends: none.
