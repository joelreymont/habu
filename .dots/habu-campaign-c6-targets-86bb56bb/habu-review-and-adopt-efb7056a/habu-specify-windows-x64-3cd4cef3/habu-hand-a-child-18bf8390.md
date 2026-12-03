---
title: "Hand a child an open file with PROCESS:PASS-FD"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-03T12:52:50.542318+01:00"
closed-at: "2026-12-03T14:15:26.645347+01:00"
---

Problem: kiba's detached refresh (sw-apart.f) needs its exit-code and caller-alive pipes in a spawned child; SPAWN passes only descriptors 0-2 on Windows (os-process/windows.f REJECTED?), and a Windows descriptor is the handle itself. Acceptance: PROCESS:PASS-FD ( PROCESS:request fd -- PROCESS:request n ) (Joel 2026-12-03) makes fd inherited by the child and answers the number the child knows it by: the next slot from 3 on POSIX, an inheritable duplicate's handle value on Windows, closed when the request is released; tests on Linux and pulsar read a byte through it. Design /tmp/jerry-kai/kiba-design-out.md 3c. Depends: none. Claim: unassigned.
