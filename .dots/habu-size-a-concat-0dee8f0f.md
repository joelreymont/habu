---
title: "Size a CONCAT call's vectors by its arguments"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:55:52.703242+01:00"
---

Problem: the generic sparql.concat call's two vectors (src/lib/sparql/emit-expression.f CONCAT-PLACE, TERMS+), one cell per argument, grow by doubling, so their peak depends on where in the arena chunk the call begins (16 KiB each at 1,255 arguments). Acceptance: each is made once at its argument count; no heavy peak rises. Depends: none.
