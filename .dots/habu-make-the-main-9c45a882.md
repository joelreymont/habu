---
title: "Make the main region's base and exit vector private"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:35:04.990754+01:00"
---

Problem: `MAIN-REGION ( -- ^u8 )` and `EXIT-VECTOR ( -- ^n )` (src/habu/layout.f:752 and :756) are public words of BOOT, so a checked program writes any of the engine's data cells although `data-base` is private.

- `: P ( n -- ) BOOT:MAIN-REGION NCOMP-DISPATCH:DECL-CELL + cell-view ! ;`, `64 P`, `: Z ( -- n ) 1 ;`, one a line: --verify-only passes it, rc 0; the load dies with E-MEMORY-FAULT, rc 110.
- `: XG ( -- ) ;`, `package XP`, `wordlist BOOT:MAIN-REGION 40 + cell-view !`, `EXPORT XG`, `;package`, one a line: it moves the current wordlist, so the load is E-PKG-CONTEXT; --verify-only is rc 0.
- `: Q ( -- ) 12345 BOOT:EXIT-VECTOR ! ;`, `Q`: the load crashes at exit, SIGBUS, rc 135.

The callers that move onto a private import, as `data-base` is imported (`private EXPORT BOOT:data-base`, src/lib/string-option.f:15): MAIN-REGION in src/core/rejection.f:173 and :180, src/core/block-heap.f:115 and src/core/dynamic-storage.f:66; EXIT-VECTOR in src/lib/at-exit.f:53.

Acceptance: each program is E-UNDEFINED at its `BOOT:` name, rc 70, in the load, tools/check.f and --verify-only; test/export-package.f holds it beside its cases at :767-808. The other public bases, `TASK:MAIN-BASE` among them, are dot 4f721c9b's.

Depends: none. Claim: unassigned.
