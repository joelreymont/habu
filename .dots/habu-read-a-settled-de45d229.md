---
title: "Read a settled IF's IN by its row like its variable"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:57:59.088046+01:00"
---

Problem: CONJUNCT-IN (src/lib/sparql/emit-triple.f:703) takes v IN (list) only when its operand is a variable (VARIABLE?), and it runs while the plan is built; so on a keyed IRI column FILTER(IF(ISIRI(?p), ?p, <urn:z>) IN (<urn:a>, <urn:b>)) keeps the read's u.ok AND u.scope, where FILTER(?p IN (<urn:a>, <urn:b>)) reads without u.scope and matches the key on c1. Acceptance: the settled IF's IN reads the row as its variable's does, pinned in emit-test. Depends: habu-compare-a-settled-0d854114. Claim: unassigned.
