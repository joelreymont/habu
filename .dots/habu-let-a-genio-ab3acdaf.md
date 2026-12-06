---
title: "Let a GENIO close end its device's blocked operations"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T21:12:34.850898+01:00"
---

Problem: GENIO's CLOSE (src/lib/genio-core.f:410-421) retires the entry, then waits in POOL:RETIRE (src/lib/pool.f:226-231, WAIT-USERS) until the device's operations return, and runs the close operation only after. A task blocked in a device's KEY, READ or ACCEPT keeps the closer looping on OS-TASK:YIELD, a core busy, for as long as the read blocks; the loop has no TASK:PAUSE, so a halt or kill of the closer is not served; closing cannot be what wakes the reader; and two tasks each inside one device's operation, closing the other's device, wait on each other for good. docs/design.md:438-446 names a socket or serial port as the REPL's console, where a close with a read pending is the normal case. Acceptance: a device has a shutdown operation (Joel named it, 2026-12-06) that makes its blocked operations return; closing a device while another task blocks in its read makes that read return; the closer uses no CPU while it waits and a halt of it is served; two tasks closing each other's device from inside operations both finish; a test shows each; spec/GenioPool.tla models a close with a user inside and TLC passes it. Depends: none. Claim: unassigned.
