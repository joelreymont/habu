---
title: Run every expression the compiler accepts
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T04:40:37.132959+01:00"
---

Problem: emit-test.f's concat family accepts 5,428 terms (GROUP_CONCAT(STR(?o + ?o + …)), :2155), but the SQL nests sparql.arithmetic 5,428 calls deep and PostgreSQL 18 rejects it before planning: 'memory exhausted at or near arithmetic' (lane srun on neubau, /tmp/carl-srun). A statement the compiler accepts cannot run. Acceptance: every expression shape the compiler accepts at its accepted size (sums, concats, boolean chains, nested IF/COALESCE: each emit-test.f family) parses and plans in PostgreSQL 18, with SPARQL's left-to-right evaluation and answers unchanged; no accepted size falls; a test fails on master. Depends: none. Claim: unassigned.
