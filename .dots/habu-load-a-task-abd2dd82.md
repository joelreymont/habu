---
title: Load a task-local as cheaply as a variable
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T00:47:32.438544+01:00"
---

Problem: a TASK:+USER slot's read compiles to ldr base; mov; movk; add; ldr and its write to ldr; mov; movk; add; str (5 instructions each), where a variable's read is mov; movk; ldr (3): Zen's CHECK-TIME countdown pays 4 more instructions a call than a variable would (disassemblies /tmp/carl-tasklocal/check-time.dis and plainvar.dis, from Zen d6b79a3e on neubau). Acceptance: a task-local slot's read and write cost no more instructions than a variable's, shown on CHECK-TIME's disassembly. Depends: none. Claim: unassigned.
