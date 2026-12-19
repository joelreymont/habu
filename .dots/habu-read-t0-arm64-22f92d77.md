---
title: "Read t0-arm64's register table from the engine's layout constants"
status: open
priority: 2
issue-type: task
created-at: "2026-12-19T22:33:20.436440+01:00"
---

Problem: src/habu/t0-arm64.f's REGS table (near :99-103) writes x9-x15 and x21-x24 as literals, while src/habu/debug.f reads the same registers from ENGINE-GPR:A64-PASS0, A64-PASS, A64-HOME0 and A64-HOMES (src/habu/layout.f :17-60), so a change to one drifts from the other (found by the float-call step 2 lane, 2026-12-19). Acceptance: REGS builds its pass and home rows from those constants; the engine's code unchanged (stage 3 = 4 and byte-identical to master's). Depends: none. Claim: unassigned.
