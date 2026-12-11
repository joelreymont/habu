---
title: Write an EXISTS a BIND reads once per level
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T16:35:00.770681+01:00"
---

Problem: a BIND of an EXISTS that meets a bound variable writes the EXISTS's subquery twice at each level (?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?o1 BIND(EXISTS{?o1 <urn:a> ?o2} AS ?b) ?o1 <urn:a> ?b } writes it four times in one level on master: the gated meeting writes the BIND's value in each branch, src/lib/sparql/emit-binding.f:11-15 and +NULL-OR), so PostgreSQL plans and runs it twice per row. Acceptance: the statement holds the subquery once per level, rows and answers equal, a test failing on the twice-written form. Depends: none. Claim: unassigned.
