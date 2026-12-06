---
title: "Read later patterns' bindings for a path alternative's arms"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T20:47:32.837608+01:00"
---

Problem: BOUND-AFTER? (src/lib/sparql/emit-union.f) answers false when the level's cell is a triple, so the patterns after a path alternative such as ?s (<p1>|<p2>) ?o never count as bound for its arms' JOINED-VARS, where the patterns after the written UNION of the same triples do; JOINED-VARS matters where two sources share one FROM table (FUSES?), and no test store has such sources, so whether any query's SQL differs is not shown. Acceptance: over a store whose two sources of one predicate share a FROM table, a path alternative followed by a pattern binding its subject emits the same SQL as the written UNION of its triples (an emit-test case that fails first; if it already passes, BOUND-AFTER?'s triple case is shown not to matter and the dot closes with no change). Depends: none. Claim: unassigned.
