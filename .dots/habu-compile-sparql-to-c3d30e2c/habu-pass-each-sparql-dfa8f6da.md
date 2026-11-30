---
title: Pass each SPARQL IN constant to PostgreSQL once
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T21:24:11.099489+01:00"
---

Problem: a keyed IN list's statement names every constant twice, as a ($n::jsonb::text) row of CTE t0 and in ARRAY[$n,...]::jsonb[], and repeats E'{}'::t || per member: 158,239 B for 4,101 constants (repro.f in 0), 47% of it t0. Acceptance: each constant's parameter appears once; the same rows on PostgreSQL for emit-test's and comp2's queries; EXPLAIN no worse. Depends: none.
