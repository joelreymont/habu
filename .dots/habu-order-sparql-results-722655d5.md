---
title: Order SPARQL results by a typed column
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:18:26.037007+01:00"
---

Problem: src/lib/sparql/emit-aggregate.f +ORDER-TERM sorts every row by sparql.order(<term jsonb>), a plpgsql function returning a composite (runtime.sql sparql.order): ORDER BY ?x LIMIT 10 over 50,000 values of one typed column takes 80-152 ms on Zen's sized fixture against 15-19 ms sorting the column itself. Acceptance: a key that is a variable bound by one typed column sorts by that column in sparql.order's order, unbound first ascending; other keys keep sparql.order; rows identical up to ties. Depends: none.
