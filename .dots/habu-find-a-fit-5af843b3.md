---
title: Find a fit by its predicate, ends and graph
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T12:06:06.701714+01:00"
---

Problem: FIND-FIT (src/lib/sparql/emit-candidate.f:481) walks a chain per predicate, quadratic in fits sharing one: 3.6% of uni240's compile. Acceptance: about one chain step per FIND-FIT, statements byte-identical, uni240's instructions lower. Depends: none.
