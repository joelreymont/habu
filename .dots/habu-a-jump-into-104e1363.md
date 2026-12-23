---
title: "A jump into the code area's unused bytes ends the same on every machine"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:32:26.796078+01:00"
---

Problem: a Habu jump into the code area's zero bytes (past the code, at CODE:END 4 -, or below CODE:START, seen at $2901000) dies by SIGILL with a register dump on arm64 (0 decodes as udf), while a jump to CODE:END throws 110 (test/memory-fault.f WILD-JUMP); on x86-64 0 decodes as add [rax], al, so such a jump runs on writing through rax until something else faults (read from the code, not run). The same program ends differently by machine. Acceptance: what x86-64 does is measured on pulsar; a jump into the area's unused bytes ends the same way on both machines, the way a jump to CODE:END does, with the crash handler reading no address outside the area; a memory-fault case runs it on every machine. Depends: none. Claim: unassigned.
