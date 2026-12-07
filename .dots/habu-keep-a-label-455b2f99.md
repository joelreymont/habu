---
title: "Keep a label read's tests beside a carried type"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:22:52.949283+01:00"
---

Problem: where a fact row carries a subject's type, the subject's own row is read untested (src/lib/sparql/emit-triple.f CARRIED-SUBJECT?), which takes its index away: on Zen's description with implies, corpus records 93, 2892 and 387 go from 3, 12 and 68 ms to 39, 27 and 540. Where the type's own row is read instead, both rows are tested, PostgreSQL merges them and counts the base's share twice: record 533 plans 60 rows for 17,150. Acceptance: a read beside a carried type keeps its tests; a read beside its type's own row is untested where that row's test implies them; answers unchanged. Depends: none.
