---
title: Fence OPTIONALs set aside past the slice
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T03:15:04.046677+01:00"
---

Problem: OPTIONALs set aside until after the slice (emit.f:376 calls OPTIONAL-JOIN directly) join their level whole, never in fences past WIDEST-WINDOW, so a sliced query with many OPTIONALs keeps the plan memory that grows with the square of its tables, which the fence rule removes for other OPTIONALs (own-optionals: 889 MB at 113 against 98 MB fenced). Acceptance: they join past the window in fences as other OPTIONALs do; an own-optionals query with ORDER BY and LIMIT plans linearly with equal answers; no corpus statement slower. Depends: habu-find-own-optionals-fe29b124.
