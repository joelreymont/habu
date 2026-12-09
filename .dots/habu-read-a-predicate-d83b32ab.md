---
title: "Read a predicate's ends from the keys text"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T22:26:53.229042+01:00"
---

Problem: the compiler cannot tell a single-valued link fetch from a filter, since a compile knows no predicate's rows, distinct subjects and distinct objects; Zen will count them per base and predicate and send them with each request. The keys text (src/lib/sparql/store.f:169, READ-KEYS) holds a predicate constant's keys as an array string only. Acceptance: a keys-text constant's value is either that array string or {"keys": <array string>, "ends": [rows, subjects, objects]}; a compile reads both and keeps a constant's ends with it; a host that sends strings compiles as today. Depends: none. Claim: unassigned.
