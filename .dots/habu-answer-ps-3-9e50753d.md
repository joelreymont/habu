---
title: Answer PS-3 and PC-3 on the grown corpus fixture
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T15:37:21.371586+01:00"
---

Problem: test/sparql/corpus/PS-3.rq and PC-3.rq (three nested EXISTS, each level a triple then a two-armed UNION, the middle test OR-ed with a constant) time out at the corpus measure's 20 s statement_timeout on the grown fixture (grow.sql) at master 1d400d64; cause not found. Acceptance: both answer on the grown fixture within the timeout, answers equal to the plain-fixture semantics, and no corpus name reads more rows than master. Depends: none. Claim: unassigned.
