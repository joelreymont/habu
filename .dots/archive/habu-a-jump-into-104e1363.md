---
title: "A jump into the code area's unused bytes ends the same on every machine"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T20:32:26.796078+01:00"
closed-at: "2026-12-23T20:42:07.820336+01:00"
---

Problem: on arm64 a Habu jump into the code area's zero bytes (at CODE:END 4 -, at the code pointer, below CODE:START) decodes 0 as udf: the crash handler admits only SIGSEGV and SIGBUS to its fault path (src/habu/crash.f:795-796), so the process dies by SIGILL with a register dump. On x86-64 the same jumps throw 110 with the record "a jump to an address holding no code" (measured on pulsar: the region is mapped r-xs, so `add [rax], al` faults with rip at the fault address and src/arch/x86-64/fault.f:395 reads it as a fetch), as a jump to CODE:END does on both. Acceptance: on arm64 a SIGILL whose pc lies in the code area on a zero word takes the fetch path and throws 110 with that record; any other SIGILL dumps and dies as now; a memory-fault case jumps to CODE:END 4 - and to the code pointer and expects caught 110 on every machine. Depends: none. Claim: unassigned.
