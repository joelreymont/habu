---
title: Give Windows debug breakpoints
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T08:55:01.756152+01:00"
---

Problem: on Windows BP-HANDLER, and TRAP are `2drop` (src/os/windows-x86-64/boot.f:566-567), so a breakpoint ends the process with 0x80000003 (STATUS_BREAKPOINT) where Linux and macOS stop at it; test/memory-fault.f's TRAP-FAULT case cannot pass on Windows. Acceptance: a breakpoint set on Windows behaves as on Linux x86-64 through the shared x86-64 fault rows (src/arch/x86-64/fault.f once it lands), and TRAP-FAULT passes on Windows. Depends: habu-throw-a-mem-404e569f. Claim: unassigned.
