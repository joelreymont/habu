---
title: "Accept construct and LINEAR: for the package's own types inside a part"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T18:01:31.480645+01:00"
---

Problem: in a part (src/<dir>/<rest>.f, forth.md Packages), construct for a family the enclosing package declares is rejected E-CONSTRUCT-UNKNOWN-FAMILY, and LINEAR: for the package's linear type E-LINEAR-OWNER (tim, Maki src/sheet/formed.f, src/parasolid.f). A part is the package's own code. Acceptance: both are accepted inside the package's parts (or a stated reason they cannot be, from forth.md), with checker tests. Depends: none. Claim: unassigned.
