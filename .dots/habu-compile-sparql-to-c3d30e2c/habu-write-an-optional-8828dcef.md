---
title: "Write an OPTIONAL union's table only when read"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-29T15:44:19.807798+01:00"
closed-at: "2026-11-29T17:48:35.207545+01:00"
---

Problem: src/lib/sparql/emit.f OPTIONAL-ITEM folds its group's union through UNION-SQL and SIDE-ITEM writes its SUBSELECT, which BY-BRANCH never reads: 361 B per source. Acceptance: an OPTIONAL union joined BY-BRANCH writes no union table; statements unchanged. Depends: none.
