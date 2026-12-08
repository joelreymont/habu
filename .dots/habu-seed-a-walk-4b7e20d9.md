---
title: Seed a walk from connected patterns only
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:35:00.000000+01:00"
---

Problem: a walk (p+, p*, p?) takes its seeds from every solution before it (src/lib/sparql/emit-walk.f NEW-WALK, REST-SEEDS), written as one MATERIALIZED CTE, so patterns that share no variable are cross joined there: `?s a ?k . ?o rdfs:label ?m . ?s t:21+ ?o` materializes every ?s row beside every ?o row before the walk starts, where the walk would join the two. Acceptance: the solutions a walk is seeded from hold only patterns connected to its seed, the others join after it; answers the same; no Zen corpus statement slower. Depends: none.
