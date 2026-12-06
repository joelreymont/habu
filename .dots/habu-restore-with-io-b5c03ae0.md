---
title: "Put WITH-IO's caller back on its devices on every path"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T20:33:11.347749+01:00"
---

Problem: WITH-IO (src/lib/genio-core.f:298-304) does not put the caller's devices back on every path. Its RESTORE-IN and RESTORE-OUT (:288-295) check OPEN? and then call INPUT! or OUTPUT!, which check again, so a close by another task between the two throws E-STATE out of WITH-IO, losing the body's code and, when the input restore throws, skipping the output restore. It also stores `in INPUT!  out OUTPUT!` before its catch, so with `in` open and `out` closed, OUTPUT! throws and leaves the task's input on `in`. Acceptance: a device another task closes at any point of WITH-IO's restore is put back as the terminal and WITH-IO throws nothing of its own; a WITH-IO whose `in` or `out` is closed throws E-GENIO-STATE with the task's input and output as they were before the call; RESTORE-IN and RESTORE-OUT store without checking, since a stale IN-CELL or OUT-CELL already answers the terminal. Depends: none. Claim: unassigned.
