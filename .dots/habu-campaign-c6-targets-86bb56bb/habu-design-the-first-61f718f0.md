---
title: Design the first microcontroller target
status: closed
priority: 2
issue-type: task
created-at: "2026-09-16T13:54:54.728386+03:00"
closed-at: "2026-12-08T10:02:41.888665+01:00"
close-reason: no one shown to meet it
---

Problem: src/arch/arm32 holds ARMv7E-M Thumb-2 instruction constructors with no lowering, image layout, load path or debug loop behind them, so no Habu program runs on a microcontroller; SwiftX's cross-target workflow (compile on the host, load over serial, inspect the running target) is the reference (docs/design.md "Models taken from other Forths"). Acceptance: a section in docs/xcomp.md "Cortex-M" fixing: the board and toolchain-free flash or serial load path, the image layout and startup, which VM words are primitives on the target, how the cooperative kernel (habu-decide-the-cooperative-b463cc1c) and vectored terminal I/O serve the serial console, the emulator or device peer under test/ used by the gate, and the first demo program; it opens the implementation dots. Files: docs/xcomp.md. Verify: the section answers each point; the child dots exist. Depends: habu-bind-compiler-targets-ff970b99, habu-decide-the-cooperative-b463cc1c. Ownership: compiler lane. Claim: unassigned.

State: the design landed in 1f0386990579 (now `docs/xcomp.md` "Cortex-M"), whose work breakdown lists the dots to open. Opening them is what remains, and it waits on habu-decide-the-cooperative-b463cc1c.

Priority: parked behind the incremental build and test work. Retain this task, the existing Cortex-M design and its dependency on the cooperative kernel decision; resume when freestanding target work is scheduled.

Design input: docs/xcomp.md "Freestanding targets".
