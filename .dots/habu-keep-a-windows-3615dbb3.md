---
title: "Keep a Windows child's whole exit code"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T11:27:16.408777+01:00"
---

Problem: src/lib/os-process/windows.f STATUS! (:611-614) keeps an exit code's low byte (code $FF and 8 lshift) when >SIGNAL maps it to no signal, so a child exiting 256 reads as exited 0, a pass, through PROCESS:RUN, PROCESS:WAIT and >STATUS (process.f:278-284, WAIT-EXIT-MASK $FF); swai's tests-windows judges suites by it (stuart, /tmp/stuart-hstatus/report.md, run on PULSAR). Acceptance: on Windows, exited carries GetExitCodeProcess's whole value; exception and kill codes keep their documented signal mapping (windows.f:4); POSIX statuses unchanged; shown on PULSAR. Depends: none. Claim: jerry, lane jb-winstatus.
