---
title: Compute a path closure from constant seeds once
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T11:39:48.150905+01:00"
---

Problem: on the corpus fixture (test/sparql/corpus/fixture.sql, with f.c, f.hc, f.d and f.lk), pd4-B and pd4-C (test/sparql/corpus/) each run for minutes, past the measure form's 20 s statement_timeout: both are FILTER NOT EXISTS around a property path whose seeds are a VALUES list of constants ((^<urn:a>/<urn:a>)+ and <urn:a>+), which reads no outer variable, over about 3000 outer rows. Acceptance: both answer within the 20 s timeout on the fixture with the same bindings (pd4-B 1047, pd4-C 9), and the closure's rows read do not grow with the outer rows; no other corpus statement reads more rows or gives another answer. Depends: none. Claim: unassigned.
