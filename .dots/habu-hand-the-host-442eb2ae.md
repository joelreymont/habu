---
title: Hand the host only constants a pattern uses
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:09:43.600086+01:00"
---

Problem: src/lib/sparql/emit-candidate.f EACH-TERM and TERM-NAMES name every interned IRI, PREFIX namespaces included (5 of 13 names for one query), so the host looks up names no pattern uses as a constant. Acceptance: a node that serves only as a prefix head is not named; SQL byte-identical. Depends: none.
