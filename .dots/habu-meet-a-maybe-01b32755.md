---
title: Meet a maybe-unbound variable by index in EXISTS and MINUS
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T23:47:06.946269+01:00"
---

Problem: an EXISTS or NOT EXISTS whose substitution binds a variable maybe (OCCUR, src/lib/sparql/emit-triple.f:139-144 on baa684d3) and MINUS (emit-fold.f:598-619) meet it by `IS NULL OR` inside a correlated subquery, which PostgreSQL tests row by row against every stored row the pattern matches, against Zen's rule that a request's cost grows with the data it reads (found by the design of habu-meet-a-maybe-80255b59, /home/joel/Work/zen/.out/lanes/nullmeet-design-fable.md, last section). No reproducer yet. Acceptance: a reproducer of each at N and 2N stored rows whose pages grow on master, and pages that do not grow with the store on rows that bind the variable once fixed, answers byte-equal. Depends: habu-meet-a-maybe-80255b59. Claim: unassigned.
