---
title: Look up an OPTIONAL a side meets without a gate
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T01:20:18.008236+01:00"
blocks:
  - habu-look-a-group-845f8e4d
---

Problem: in a kept EXISTS, an OPTIONAL that OPTIONAL-LOOKUP? would look up, whose FILTER scope names a side (SIDE-MEETS?, src/lib/sparql/emit-fold.f +OPTIONAL-TABLE) and which GATED-OPTIONAL? does not gate, is joined whole: PostgreSQL reads its table in full, a read that grows with the base. Example: SELECT * WHERE { ?s <urn:anchor> ?o FILTER EXISTS { ?o <urn:maybe> ?w OPTIONAL { ?w <urn:a> ?z } OPTIONAL { ?w <urn:b> ?z } OPTIONAL { ?w <urn:maybe> ?v . ?v <urn:a> ?y OPTIONAL { ?y <urn:b> ?z } FILTER (?z != <urn:n:1> && ?z != <urn:n:2>) } } }, whose last OPTIONAL is a plain LEFT JOIN. Acceptance: that OPTIONAL is read per row of the group it is pinned to, with master's answers; no other corpus statement reads more rows; a test fails on today's SQL. Depends: habu-look-a-group-845f8e4d. Claim: unassigned.
