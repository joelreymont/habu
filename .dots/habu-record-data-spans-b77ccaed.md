---
title: "Record data spans for the kernel's data words"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T18:56:07.855888+01:00"
---

Problem: DCQ and DLBL in src/arch/arm64/icode.f lay data in the kernel object without recording a data span, so a walk of the kernel's text cannot tell data from code: test/kernel-homes.f (lane 2 of the T0 register design) stops at NCOUNT because the primitive table after it is unmarked data, leaving any code after the table unchecked for writes of x21-x24 (found by the catch-registers lane, /tmp/jb-t0catch). Acceptance: every data-laying word records its span as the existing data spans are recorded; the kernel-homes walk skips data by span and covers the whole text; the disassembler and the code dump read the spans the same way; stage 3 = stage 4; the suite passes. Depends: none.
