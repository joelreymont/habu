---
title: Compare a constant without converting it at plan time
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T00:57:17.995707+01:00"
---

Problem: src/lib/sparql/emit-triple.f +CONSTANT (:248) writes a constant compared with a native column as col = <in-function>($n), which PostgreSQL converts while planning each statement; with the converted value written instead, the load corpus planned 88 ms faster of 3,122-3,238 ms (2.8%, hunt v7, answers equal). Acceptance: a constant compared with a native column reaches the statement in the column's own type, its conversion done once outside planning, answers and rejections unchanged; corpus planning falls by about that much. Depends: none. Claim: unassigned.
