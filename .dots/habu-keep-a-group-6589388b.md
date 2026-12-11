---
title: "Keep a group's column when only its shape narrows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T08:29:08.683894+01:00"
---

Problem: MERGE's WITHIN? arm (src/lib/sparql/emit-binding.f, from ee731ff914) moves binding s to o's column when o's native shape lies within s's. PostgreSQL copies plain equalities across joined columns but not <>, COALESCE or EXISTS, so those filters stay on the moved column and run after the node join: tender:51 reads 1482 -> 2217 rows, tender:44 346 -> 513, zq-tender:1383 34193 -> 48042 (lane nshape, /tmp/carl-nshape). Acceptance: s keeps its column and takes only o's narrower shape; those lines read the parent rule's rows or fewer with equal answers; emit-test passes. Depends: none.
