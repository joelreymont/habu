---
title: "Keep the test host's number shapes disjoint"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:31:44.808483+01:00"
---

Problem: test/sparql/host.sql sparql_test.decimal accepts 2.5, which sparql_test.number also holds, where src/lib/sparql/store.f says different shapes hold disjoint terms; a join of the two columns (t:97 with the typed-edge source t:94) answers nothing where sameTerm finds pairs. Acceptance: the host's shapes are disjoint and src/lib/sparql-test.f's edge numbers still cover a decimal column. Depends: none.
