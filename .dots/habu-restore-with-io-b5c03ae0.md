---
title: "Restore WITH-IO's devices without a check-then-store race"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T20:33:11.347749+01:00"
---

Problem: WITH-IO's RESTORE-IN and RESTORE-OUT (src/lib/genio-core.f:279-285) check OPEN? and then call INPUT! or OUTPUT!, which check again; a close by another task between the two throws E-STATE out of WITH-IO, though a device closed before the check is put back as the terminal. Acceptance: a device another task closes at any point of WITH-IO's restore is put back as the terminal and WITH-IO throws nothing of its own; RESTORE-IN stores the handle (a stale IN-CELL already answers the terminal) and RESTORE-OUT takes the device's write handler and the terminal fallback from one FIND. Depends: none. Claim: unassigned.
