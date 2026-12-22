---
title: "State a caught memory fault's word and address"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T11:48:31.791549+01:00"
---

Problem: a memory fault caught by a task (C-CRASH-THROW, src/habu/crash.f, the throw of EXIT-STATUS:MEMORY-FAULT) carries no text: its word and address go only to stderr from the signal handler ("= in: BEND-CREASE$"), so Maki's van import, which now fails one Part alone, cannot say where it faulted (tim, /tmp/tim-jerry-fault-text.md; Maki dot maki-report-a-fault-00007e4a). Acceptance: the task that catches the fault reads its word and address through REASON:TEXT$ (for example "read or write at 0x8 in BEND-CREASE$"), even while another task faults at once; with habu-print-an-ffi-d1d7964f a caught fault then prints nothing; design: /tmp/jerry-bugs/design-fault-text-result.md; its four per-task layout cells take the names Joel approved 2026-12-22: FAULT-THROW-CELL, FAULT-ADDRESS-CELL, FAULT-AT-CELL, FAULT-OWNER-CELL. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-faulttext.
