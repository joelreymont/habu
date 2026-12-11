---
title: "Step a sequence path's closure as cheaply as by hand"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T12:23:40.542015+01:00"
---

Problem: on the corpus fixture (test/sparql/corpus/fixture.sql), the recursive CTE the compiler writes for ?m (^<urn:a>/<urn:a>)+ ?z from three VALUES seeds, computed once, takes 6.0 s and reads most of pd4-B's 40.1M rows in a per-row LATERAL step; one WITH RECURSIVE whose step joins the two hops as plain joins gives the same pairs in 50 ms. Acceptance: the compiled closure for that statement reads no more rows than the hand-written one, with equal bindings, and pd4-B answers well inside the measure form's 20 s statement_timeout; no other corpus statement reads more rows or gives another answer. Depends: none. Claim: unassigned.
