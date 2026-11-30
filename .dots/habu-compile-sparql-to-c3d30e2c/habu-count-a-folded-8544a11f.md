---
title: "Count a folded SPARQL union's reads"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T15:49:13.345530+01:00"
closed-at: "2026-11-30T16:21:20.001853+01:00"
---

Problem: src/lib/sparql/emit.f RUN skips folded rows unions in BRANCHES, so the patterns JOIN-ROWS folds count no reads against MOST; over 400 sources each with its own rows F and subject shape, ?s ?p<i> ?o<i> of k=2..5 patterns compiles in 1.18-2.03 MB, and n=100 k=20 in 1.84 MB. Acceptance: a folded union counts the reads its unions count unfolded; emit-test.f's family over that description stays within 1 MiB at every k; folded statements otherwise unchanged. Depends: none. Claim: unassigned.
