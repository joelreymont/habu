---
title: Prove a group empty where a FILTER before its OPTIONAL holds false
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T04:50:44.505091+01:00"
---

Problem: a FILTER on a variable bound before an OPTIONAL writes its false into the OPTIONAL's left-rows CTE (row_number() … WHERE false), so the group's own WHERE never holds false and TESTED does not prove the group empty: SELECT ?s WHERE { ?s <urn:a> ?x MINUS { ?s <urn:b> ?o { ?o <urn:a> ?y FILTER(isLiteral(?y)) OPTIONAL { ?y <urn:a> ?w } } } } writes a NOT EXISTS body with two materialized CTEs over WHERE false (also OPTIONAL { { ?s <urn:b> ?z FILTER(isLiteral(?z)) } }). Acceptance: such a group compiles to its proof (no CTE over WHERE false); answers equal; no corpus statement reads more rows. Depends: none. Claim: unassigned.
