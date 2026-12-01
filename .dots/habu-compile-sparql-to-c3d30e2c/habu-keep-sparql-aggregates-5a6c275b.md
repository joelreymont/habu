---
title: Keep SPARQL aggregates and paths over 400 own-rows sources within 1 MiB
status: closed
priority: 2
issue-type: task
created-at: "2026-12-01T08:36:26.540873+01:00"
closed-at: "2026-12-01T19:04:45.330975+01:00"
---

Problem: 80 of 3,000 random queries on a store of 400 sources, each with its own rows table and subject shape, map more than 1 MiB to compile (112 before the union and name fixes), though each is under 16,384 characters: SELECT (MIN(?v4) AS ?n) WHERE{?s ?v4 ?v1} peaks at 1,097,728 B where SELECT * of the same pattern takes 409,600 B, and SELECT ?v1 ?v5 WHERE{OPTIONAL {?v0 <urn:p:330>|(!<urn:p:251>+)? ?v5, ?v3 . } } passes 1 MiB too. Acceptance: those queries and every other random query of that store compile within 1 MiB with statements unchanged, and an emit-test sweep family of aggregates over such a store holds them there. Depends: none. Claim: unassigned.
