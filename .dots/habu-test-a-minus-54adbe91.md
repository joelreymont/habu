---
title: "Test a MINUS's unconnected parts apart"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T21:59:03.399458+01:00"
blocks:
  - habu-test-an-exists-8e602354
---

Problem: a MINUS body of parts no body variable links is one NOT EXISTS over their product, and PostgreSQL reads the whole second part per row though the first is empty: SELECT ?s WHERE { ?s <urn:v> ?x MINUS { ?m <urn:b> ?x . ?y <urn:a> ?z FILTER (?x != ?z) } } takes 17 s on carl_wsjj_plain (2,000 rows x 5,999) and passes 60 s on carl_wsjj_grown; without the FILTER 488 ms and 47.9 s (MINUS-STEP, src/lib/sparql/emit-fold.f, compiles the group whole). A split is exact where a part always binds a variable the left side always binds: the row is removed iff each part has a compatible solution. Acceptance: such a body is tested part by part, so a row reads no second part once the first is empty; both queries read a count of rows linear in their data; answers unchanged; a body without such a part keeps its whole test. Depends: habu-test-an-exists-8e602354. Claim: unassigned.
