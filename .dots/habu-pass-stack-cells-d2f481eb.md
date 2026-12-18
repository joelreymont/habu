---
title: Pass stack cells in registers on x86-64
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T22:44:18.070026+01:00"
---

Problem: once T0 words have a register entry (dot habu-measure-and-design-3cb1bcbd, design /tmp/jerry-bugs/stackpass-design-result.md), arm64 passes 7 cells each way but x86-64 passes 0, so its calls still spill and fill every cell through memory. Acceptance: x86-64's EMIT-PASS-N is 4 (half its 8-vreg pool), its breakpoint trampoline pushes the pass registers before the trap as arm64's does, and on pulsar the x86-64 engine builds with stage 3 = stage 4, its suite passes, a load's instructions fall, and test/memory-profile.f asserts SAYS-FILL on x86-64 too, its x86-64 gate removed. Depends: an x86-64 host; Joel 2026-12-16 (interview): x86-64 work waits while pulsar is unreachable.
