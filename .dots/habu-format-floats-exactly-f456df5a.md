---
title: Format floats exactly in FMT
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:43:13.181388+01:00"
---

Problem: FMT:SB-FIX (src/lib/fmt.f) scales by 10^k in binary floating point, adds 0.5 and truncates, so its digits are those of the scaled double, not of the value (0.1 at 18 places prints 0.100000000000000000; the value is 0.1000000000000000055...), and it rejects with E-FMT-OVERFLOW any value whose scaled magnitude passes 2^63 (1e10 at 10 places), a limit FMT sets itself; SB-SCI rounds an exact tie up. swai keeps its own exact formatter (TEXT +G and +F, ties to even) to answer as .NET does. Acceptance: SB-FIX and SB-SCI print the digits of the exact binary value, an exact tie rounding to even as C's printf and .NET do, for every finite double and every place count they accept, with no overflow rejection; tests pin ties, subnormals and the largest double; swai's TEXT +G and +F build on them instead of their own digits. Depends: none. Claim: unassigned.
