---
title: Replay a generic fetch of a float as a float
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T02:44:44.453096+01:00"
---

Problem: src/habu/t0.f OP+ records code 72 (a float @) only when FLOAT-CELL? holds at publication; a generic copy word such as ': GET ( ^t -- t ) @ ;' publishes its @ with cell type t, so a mention at t = r (': GET-USE ( r ^r -- r ) GET f+ ;') replays code 5 and moves the integer load into a float register (ldr x9 then fmov d17, x9). The float-bind fix (1f8bbdf) records its mask at publication and has the same limit. Acceptance: a mention of a generic copy word that fetches or binds at type r loads into a float register with no fmov (a code-dump-arm64 case), and x86-64 alike. Depends: none. Claim: unassigned.
