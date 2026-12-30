---
title: "Find a mesh's edge without walking its vertex"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T07:21:31.623828+02:00"
---

Problem: DELAUNAY:FIND (src/lib/delaunay.f) walks a vertex's triangles one by one, so a vertex of many neighbours costs its degree at every look: a body whose loops cross by 3e-8 mm took Maki's mesher over 100 s to reject at two sizes, PREV and NEXT about 47% of it (30 December 2026, Maki's src/brep.f on random hairline bodies). Acceptance: measured first on a fan of 100,000 triangles round one vertex; an edge is found in time that does not grow with the degree, or the walk starts where the last one ended; every triangulation of test/delaunay's sets stays the same to the index. Depends: none. Claim: unassigned.
