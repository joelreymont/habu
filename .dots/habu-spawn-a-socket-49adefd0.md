---
title: "Spawn a socket-activated child with PROCESS:SOCKET-ACTIVATED"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T07:06:00.969253+01:00"
---

Problem: no spawn knows the child's pid before it runs, so a caller handing listeners to a child wraps it in /bin/sh -c 'LISTEN_PID=$$ exec ...' (src/lib/net/http-test.f ~4685-4693; tim's Maki view-host change waits on this). Joel 2026-12-21 named the option PROCESS:SOCKET-ACTIVATED ( request -- request ). Acceptance: on Linux the child's environment gets LISTEN_PID (its own pid, written in the spawn code after the clone and before exec) and LISTEN_FDS (the descriptors the request maps from 3); a macOS or Windows build calling it is E-UNDEFINED, as PROCESS:EUID is on Windows; http-test.f's passed-socket cases use it instead of /bin/sh; a test shows LISTEN_PID equals the child's pid. Depends: none. Claim: unassigned.
