---
title: Keep a kept address when a load through it runs in a leaf loop
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:43:46.627929+01:00"
---

Problem: since 55fc7b4d a leaf loop still rebuilds a data address every iteration where the value loaded through it is written over the address's vreg: TBASE in both CHECK-SCAN-WALK blank loops, TBLEN in the second, TOKFOLD's buffer 0x80343370, SCOPE-CODE-KIND's table 0x80376160, most of the 34.5M instructions leaf loops spend on wide builds on the Zen load (/tmp/jb-constcnt ngroups.tsv, master a26463d3); lane 1's design sends a fetch through a kept address to a free vreg (KEEP-CELL?). Acceptance: the cause found (a fetch or copy-word step that loads in place despite the fact, or no free vreg) and fixed there, those loops building each address once per entry; the 9351 programs identical; x86-64 and Wasm output byte-identical; the Zen load's instructions lower and cycles not higher. Depends: none.
