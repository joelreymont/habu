---
title: Give arm64 kernel helpers records as x86-64 has
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T13:47:38.778172+01:00"
---

Problem: x86-64 gives every hand-written kernel helper and boot or handler routine its own internal record (change ulmrkzny in the x86-64 frames stack), so profiles and crash maps name them ((ENTRY), (SOURCE-FILE-ARM), (CRASH-HANDLER), (LFAULTREC)); arm64's equivalents have no record and show as (unknown) or gaps, so the two machines report different rows for the same program (feature review of the stack). Acceptance: arm64's helper code has records the same way (HELPER-REGISTER), its code map shows only data gaps, and the profiler probes name the same rows on both machines. Depends: none. Claim: unassigned.
