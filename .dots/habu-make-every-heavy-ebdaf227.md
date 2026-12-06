---
title: Make every heavy family measure what it names
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T22:24:12.441106+01:00"
---

Problem: src/lib/sparql/emit-test.f heavy families that measure no compile of their construct: opt-nested-bind and opt-nested-sum are rejected at every size, 0 included. Acceptance: each family's largest accepted size compiles a live query of the construct its label names, within HEAVY-MAP; any rejection left is one the query's size or the 1 MiB rule calls for, with its cause stated in the test. Depends: none. Claim: unassigned.
