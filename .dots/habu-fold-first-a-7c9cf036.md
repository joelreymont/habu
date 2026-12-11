---
title: Fold first a union whose arms meet the outer row
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T22:32:39.351401+01:00"
---

Problem: in a group run per outer row (src/lib/sparql/emit-fold.f GROUP-UNION-STEP, src/lib/sparql/emit-union.f IN-ARMS?), a union whose arms meet the outer row bare folds after rows that do not meet it, so each outer row reads those rows whole (corpus ST-1, JM-1). Acceptance: the emitter folds such a union first and links the earlier union in its arms; ST-1 reads at most 17,997 rows and JM-1 on the grown fixture at most 239,960, answers equal to before; no corpus statement reads more rows than before. Depends: none.
