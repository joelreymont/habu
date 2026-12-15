---
title: Delete the uncalled register-file and routine-contract words
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T18:31:59.713449+01:00"
---

Problem: src/arch/arm64/machine.f's REGFILE-OF (near :68-77) and the routine-contract builders in src/compiler/native/abi.f (near :42-126) have no caller outside their own files (rg over src, tools and test, found by the T0 register design), and their comment, no value survives a call in a register, becomes false once T0 keeps locals in x21-x24. Acceptance: every caller searched in Habu and every repository that loads it (rg -i --no-ignore, consumers included); the words with none deleted, with whatever in their files only they use; stage 3 = stage 4; the suite passes. Depends: none.
