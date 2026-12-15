---
title: Prove a group empty where its WHERE holds false
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T20:01:53.458199+01:00"
---

Problem: a group whose fold leaves a WHERE that holds false (HOLDS-FALSE?, src/lib/sparql/emit-plan.f:2036), such as a join of a variable whose shapes cannot meet, is not RELATION-EMPTY? (src/lib/sparql/emit-fold.f:4967 marks only dead items), so what encloses it writes a set or membership over `… WHERE false` instead of folding it: the nest `?s <urn:b> ?o FILTER NOT EXISTS { ?m <urn:v> ?o FILTER NOT EXISTS { ?z <urn:r> ?x FILTER(?z = ?m) } }` over emit-test's DISJOINT-STORE, compiled as level sets, writes a MATERIALIZED set `… CROSS JOIN t.b AS t18 WHERE false` and its membership where the correlated compile proves `AND true`. Acceptance: that nest compiles to the proof, with no set CTE and no membership; a test fails on today's SQL; no corpus statement reads more rows. Depends: habu-read-a-not-16ad6304.
