---
title: Point a MOST rejection at the read past it
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T14:40:26.236500+01:00"
---

Problem: a read past MOST made with PLAN-NODE left at the query's root is rejected at the query's start, `found SELECT`: a grouped query's reads (GROUPS, src/lib/sparql/emit-branch-aggregate.f, around GROUPED), the trailing VALUES' (JOIN-VALUES), an ORDER BY key's (CONDITION-KEYS, src/lib/sparql/emit-aggregate.f), and the read of a SELECT DISTINCT that validate.f's DISTINCT-GROUPS turns into GROUP BY (`SELECT DISTINCT ?f ?o ... ORDER BY ?f` over TEST-MOST's ONCE-LINES body, 248 lines: `2:1 found SELECT`). Charging them to their nodes is not enough: the GROUP BY node (parse.f:121), each ORDER BY key's (expression.f:876, :881), the trailing and inline VALUES node (pattern.f:658) and DISTINCT-GROUPS' node (validate.f:701) are made after their bodies are read and carry the place of the token after them (`found the end of the query`); each takes its first token's place with NODE-TOKEN!, as the alias node does (expression.f:898). Acceptance: past MOST each of these points at its own place (the GROUP BY key or first aggregate, the VALUES, the key, the first projected name), each pinned by a TEST-MOST case. Depends: none.
