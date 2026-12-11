---
title: Read a semi level under a kept EXISTS as one run per row
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T17:28:56.957137+01:00"
---

Problem: EXISTS-LEVEL? (src/lib/sparql/emit-union.f) now treats a semi level under a kept EXISTS as kept, as it runs once per outer row, but PER-ROW? (src/lib/sparql/emit-fold.f:3453, read by MEMBERS-LAST :3550) answers false for it and EXISTS-PLACE (emit-fold.f:4871) treats it as under a semi join for the far rule. Acceptance: both read such a level as EXISTS-LEVEL? does, through one word; corpus statements that change read master's rows or fewer. Depends: szwmnrno (Write a union's link in its arms under a kept EXISTS) landed.
