---
title: "Grow the debugger's breakpoint table"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T20:23:03.846140+01:00"
---

Problem: BREAKPOINT:SLOTS 8 (src/habu/layout.f:225; "bp: table full" src/habu/debug.f:415) is built into both trap handlers (src/habu/habu2.f:228-248 C-BP-TRAMP/C-BP-SCAN; src/os/linux-x86-64/boot.f:350-351, :423-426) and their trampolines are a block reserved at boot (src/habu/boot-x64.f:165-173, src/arch/arm64/boot.f:193-198; CP starts past it), so a REPL rollback cannot free them (debug.f:77); the table sits in the DATA header $36D0-$37D0 (layout.f:232, data-claims.f:160). Any number needs trampolines placed by need where rollback cannot reclaim them and within branch reach, and a handler that finds a grown table; the code band's growth is habu-design-growing-the-a90335d3's to settle. Census: /tmp/jerry-bugs/caps-A.md. Acceptance: any number of persistent breakpoints on arm64 and x86-64; a replaced table is never freed under a trapping thread; debugger suites pass with more than 8. Depends: habu-design-growing-the-a90335d3. Claim: unassigned.
