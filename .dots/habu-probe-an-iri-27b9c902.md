---
title: "Probe an IRI IN list by its members' ids"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:12:04.493513+01:00"
---

Problem: FILTER (?s IN (<urn:test:1>, <urn:test:2>, <urn:test:3>)) over a variable-predicate store (one arm per predicate, /tmp/carl-inl2/out/v/idx-3-today.sql) writes t1.v0 IN ($1,$2,$3) on the union's term column t.term_N(u.s); pushed into each arm it tests a function of u.s, so no arm probes u.s's index (400 sequential scans, 0 index scans with an index on s), where ?s = <iri> writes u.s = f.id(...) in the triple. Acceptance: an IN of IRIs or other keyed terms on a keyed column compares the column against the members' ids, each arm probes the index (EXPLAIN), answers equal; a test that fails on master. Depends: habu-plan-a-long-3dedb8b9.
