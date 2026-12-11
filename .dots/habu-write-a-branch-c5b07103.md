---
title: "Write a branch's FILTER inside its fence"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T04:53:39.413694+01:00"
---

Problem: in RV2-u-f108-61 (test/sparql/corpus/), the union branch { ?v6 <urn:b> ?v9 FILTER(?v9 = <urn:n:1>) } writes its FILTER outside derived table t20's OFFSET 0 fence; PostgreSQL pushes no condition through OFFSET (PostgreSQL 18.6 allpaths.c:3638), so its f.b arm is a sequential scan where index b_o_idx could serve (hunt pexe, /tmp/carl-pexe/rv2.txt, plans/). Acceptance: a group's FILTER on a variable its fenced branch binds is written inside that fence; RV2's f.b arm reads by the index; answers unchanged; no corpus statement reads more rows or runs slower than mst1's time plus a tenth; a test fails on master. Depends: none. Claim: unassigned.
