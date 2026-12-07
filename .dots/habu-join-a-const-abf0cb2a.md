---
title: Join a constant GRAPH branch by its arms
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:43:01.345051+01:00"
---

Problem: EXACT-MEMBER? (src/lib/sparql/emit-union.f:193) admits no branch that is only GRAPH <g> {B}, so such a branch never joins by arms: {A} UNION {GRAPH <g1> {{B} UNION {C}}} after a driver writes 659 bytes where the same query with the GRAPH written in each branch writes 594, and GRAPH ?g {{A} UNION {B}} gets no arms. Acceptance: such branches join by arms as their spelled-out forms do, statements no longer than those forms, held by a test. Depends: f94586d4.
