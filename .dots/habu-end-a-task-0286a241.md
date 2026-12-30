---
title: Throw a machine-stack overflow on Windows on its thread
status: open
priority: 2
issue-type: task
created-at: "2026-12-29T23:31:31.356066+01:00"
---

Problem: on Windows, a machine-stack overflow in Habu code still ends the whole program with exit 102 (docs/forth.md, "and a machine-stack overflow on Windows keep the record and exit 102"; docs/debugging.md, E-STACK-BOUNDS, "except on Windows"), where on Linux it is a throw of EXIT-STATUS:STACK-BOUNDS on its thread that a catch or the task's join answers, so in a Windows server one request's recursion still ends every other client's work. Acceptance: a machine-stack overflow in Habu code on Windows is a throw on its thread, with its record, as on Linux; both docs drop the Windows exception; a test shows it caught on Windows. Depends: none. Claim: unassigned.
