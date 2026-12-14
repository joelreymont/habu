---
title: Drive an ordered, limited SPARQL query from its walk
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T10:48:44.191472+01:00"
---

Problem: when a query orders by a variable an index walks (Zen's id:written-at) and has a LIMIT, src/lib/sparql emit.f SLICE-SQL and +ORDER put ORDER BY and LIMIT over the flat join, so PostgreSQL's estimate decides whether it walks: the same Tender query is planned from every matching row without the inner sub-select's LIMIT, or with one of 8,000 (1.4 s and 0.58-1.9 s against 18 ms on disc3_seed, Tender designs /tmp/kzi/des-pages/design.md d3 and /tmp/kzi/disc4 b1 against b3). Acceptance: the emitter drives such a query from its walk, joining the rest per row behind the LATERAL ... OFFSET 0 fence emit-triple.f already uses, so the plan does not rest on the estimate; a test on the emitted SQL; the disc4 b1 shape measured bounded on disc3_seed. Depends: none. Claim: unassigned.
