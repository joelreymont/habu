---
title: "Keep a star's unions linear past a dropped binding"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T13:24:46.424147+01:00"
blocks:
  - habu-relabel-a-star-fd1589b7
---

Problem: the star lane (habu-relabel-a-star-fd1589b7) keeps an arms table's alias only when it comes straight after another in one LATE loop (src/lib/sparql/emit-arms.f header); a union folded after a binding is dropped writes every live column of r again, so a chain of union pairs with drops between them still grows its SQL and compile as the square of its unions. Acceptance: in such chains the SQL bytes and compile CPU grow linearly with the union count (a 30- and a 60-union chain measured); SQL otherwise identical; no peak up past one 64 KiB chunk and no accepted limit down; no Zen corpus statement slower. Depends: habu-relabel-a-star-fd1589b7. Claim: unassigned.
