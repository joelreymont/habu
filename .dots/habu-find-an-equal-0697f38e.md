---
title: "Find a clause's read or needed column by digest"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:09:43.537455+01:00"
---

Problem: src/lib/sparql/emit-plan.f CLAUSE-READ? walks every column a strict condition of the clause reads, per column it needs, comparing texts (HEAD=) with no digest, so a clause of n needs and reads costs n^2 text compares: 71% of a 255-need compile (13.65 ms), 49% at 170, 26% on test/sparql/wide-store.json with 169. +NEED walks its needs twice per column added (NEEDS?, then to the tail): 1.6-5.4% of those compiles. Acceptance: a clause finds a column it reads or needs by digest without a walk; those compiles measured lower with CLAUSE-READ?, NEEDS? and +NEED together under 3% of each; SQL byte-identical. Depends: none.
