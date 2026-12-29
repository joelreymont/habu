---
title: End a task, not the program, when its stack overflows
status: open
priority: 2
issue-type: task
created-at: "2026-12-29T23:31:31.356066+01:00"
---

Problem: a task whose recursion runs past its machine stack, or past its data, return or loop stack, ends the whole program with exit 102 (src/habu/crash.f, cases 1 and 5); no catch and no TASK:JOIN sees it, so in a server one request or one file ends every other client's work. A memory fault in Habu code is already a throw on its own thread (case 6). Reproducer: a task that recurses without end inside a catch; hb --load ends with 102 and the line after the join is never printed: require src/lib/task.f, : DEEP ( n -- n ) dup 0< if exit then 1 + recurse 1 + ; in a TASK:NEW task, joined by the main thread. Zen meets it with a file nested some 170,000 levels deep; Zen now sizes its reader's stacks for the deepest file it takes, which cures that one path only. Acceptance: an overflow in Habu code is a throw of EXIT-STATUS:STACK-BOUNDS on the thread it happens on, with its record as today, so a catch or the task's join answers it and the other tasks run on; an overflow inside C code, or while a fault is delivered, still ends the program; docs/forth.md's sentence on the stack guard says so; a test shows a caught overflow of each of the four stacks on each target. Depends: none. Claim: unassigned.
