---
title: "Leave a missed OPTIONAL's copied BIND unbound"
status: open
priority: 1
issue-type: task
created-at: "2026-12-07T16:43:12.038471+01:00"
---

Problem: NULL-COPY? (src/lib/sparql/emit-item.f) leaves a BIND's copy of a variable out of the OPTIONAL's lateral table when the variable's final binding is NULL on a missed row, but an item after the BIND may have given the variable another value than the one copied. SELECT * WHERE { ?s <urn:test:105> ?n OPTIONAL { ?s <urn:test:104> ?v BIND(?v AS ?k) ?v <urn:test:105> ?z } }, 104's object a constant of the store, binds ?k on every ?s the OPTIONAL does not match: a wrong answer. Acceptance: ?k is unbound there, with a result case in src/lib/sparql-test.f that fails today; no other statement changes unless its copy is of a replaced value. Depends: none.
