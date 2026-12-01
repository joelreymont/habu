---
title: "Qualify every definer's generated words"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T13:00:52.542141+01:00"
---

Problem: DYNAMIC-BUFFER, HEAP, DEFER-LAYOUT-BUFFER and ARENA glue their generated words to the instance name (POSES-RESERVE, AR-NEW; src/core/dynamic-storage.f DECLARE, layout-buffer.f COMPANIONS, arena.f), and a private STRUCTURE, ENUM or SUMTYPE does the same (P-MAKE, FAMILY-VARIANT), faking a namespace (docs/forth.md:109). Joel 2026-12-01: fix the naming. Acceptance: no definer makes a hyphen-glued word: outside any package NAME:TAIL, a public instance PKG-NAME:TAIL (hyphens doubled, as a public family's today), a private one TAIL in a part of its package named for it, spelled NAME:TAIL inside the package; Habu's callers, the card and forth.md follow; consumer owners get the old-to-new list before the install. Depends: none. Claim: unassigned.
