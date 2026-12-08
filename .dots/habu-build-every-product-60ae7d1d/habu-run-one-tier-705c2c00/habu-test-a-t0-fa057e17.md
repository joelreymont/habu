---
title: Test a T0 unit past 4096 bytes
status: closed
priority: 2
issue-type: task
created-at: "2026-10-29T05:44:50.043954+02:00"
closed-at: "2026-12-08T10:02:41.517803+01:00"
close-reason: no one shown to meet it
---

Problem: no test compiles a definition whose code passes 4096 bytes with a branch patched beyond that point. T0 writes into a vector that grows (src/habu/t0-arm64.f W32+, VEC:ENSURE) and patches branches later (W32!), so an address kept across a growth would write the patch into freed memory, and only a definition that large shows it. Acceptance: a test defines a word of the shape `: BIG ( n -- n ) dup 0< if`, then `1 + 3 xor` 1500 times, then `then ;`, with enough code before a second `if` that it too is patched past byte 4096, and checks both arms: the first shape gives 5995 for -5 and 5 for 5. The test is first seen to fail on an engine altered to keep the buffer's address across a growth. Depends: none. Claim: unassigned.
