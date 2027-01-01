---
title: Test that a finally frame lets go of its hold
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T12:42:03.601656+01:00"
---

Problem: no test fails if the decrement of REASON-ABI:HOLDS-CELL is taken out of a finally or c2-invoke frame (src/habu/habu1.f:3672, src/habu/kernel-x64.f:1414, src/arch/wasm/link-routines.f); the depth would then grow with every throw and each level keep a text's memory. Found by review. Acceptance: a case in src/lib/reason-test.f fails with the decrement taken out on each machine, and reads no private cell. Depends: none. Claim: unassigned.
