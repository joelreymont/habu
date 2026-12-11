---
title: Read a union once under a pulled-up seed EXISTS
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T02:56:40.680183+01:00"
---

Problem: with each distinct seed's FILTER tested before its walk (Habu change sxulnplm, workspace carl-pathm), pd4-c2r4 reads 675,593 rows against master's 324,140 (pd4-c2r8 725,099 against 179,872 for the walk form before it). The innermost seed EXISTS { ?o4 <urn:a> ?o5 } is written as a semi-join over the union f.a + f.q; PostgreSQL pulls it up as a Nested Loop Semi on the distinct seeds and scans the f.q arm, whose subquery carries a WHERE, once per seed (788 loops of 751 rows), where the earlier form read the union once (5,505 rows). Plans: /tmp/carl-pathm2/plans. Acceptance: the cause is found and fixed where the EXISTS is written; pd4-c2r4 and pd4-c2r8 read no more rows than master and the earlier walk form; answers equal; no corpus statement slower. Depends: none.
