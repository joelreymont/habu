---
title: "Grow the arm64 assembler's fixup tables"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T20:41:43.220645+01:00"
closed-at: "2027-01-02T10:51:55.781445+01:00"
---

Problem: src/arch/arm64/icode.f:26-31 ICODE-TAB-CELLS $2000 sizes three fixed fixup tables the census missed (found by the engine-caps design, 2026-12-22; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Acceptance: the tables hold any number of fixups, or one shown to be a fact gets the fact in its comment; a link with more fixups than $2000 builds; the engine converges. Depends: none. Claim: unassigned.
