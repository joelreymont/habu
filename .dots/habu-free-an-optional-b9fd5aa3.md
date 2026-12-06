---
title: "Free an OPTIONAL group's records once its item is built"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:07:49.082529+01:00"
---

Problem: OPTIONAL-ITEM (src/lib/sparql/emit-item.f) compiles the OPTIONAL's group with GROUP-SQL in the enclosing arena with no region, so the group's items vector, triple item, narrowing records and fold scratch stay until the statement ends, though only the OPTIONAL item and what it points to are read after (its FROM, WHERE, column bindings, filters list and branches). Nested, that is about 1.5 to 1.8 KB a level: 36% of emit-test's opt-nested peak at k=120, and it puts k levels of FILTER EXISTS { ?o0 zen:has ?o1 OPTIONAL { ?o1 zen:has ?o2 FILTER(?o2!=0) ... FILTER(?o2!=9) FILTER EXISTS { ... } } } on the wide store past HEAVY-MAP (1,081,344 at k=70). Acceptance: that nest is a heavy family in TEST-HEAVY and maps at most HEAVY-MAP at every accepted size, and opt-nested's peak at k=120 drops by the group bytes freed. Depends: none. Claim: unassigned.
