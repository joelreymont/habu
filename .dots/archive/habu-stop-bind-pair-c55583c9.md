---
title: "Stop BIND-PAIR's peer dying on a rejected unbind"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T23:31:36.751734+01:00"
closed-at: "2026-12-19T23:43:42.950181+01:00"
close-reason: "BIND-PAIR's peer retries its unbind while the main task's transient BUSY rejects it E-TASK-STATE; ON-ONE-CPU pins the process on Windows (SetProcessAffinityMask); a peer that throws fails the case through a 10 s bounded wait on BACK naming its code."
---

task-test parks for good in TASK-TEST-BIND-PAIR on Windows: a deadlock, not a slow case.

Cause: src/lib/task-test.f:2504, BIND-PAIR-STEP, calls BIND-SLOT TASK:CONTEXT-UNBIND outside any catch. CONTEXT-UNBIND (src/lib/task.f:1467-1472) rejects with E-TASK-STATE (-3604) while the main task's CONTEXT-BIND holds the entry BUSY (src/lib/task.f:1455). The throw ends the peer silently (TASK-RUN records it, src/lib/task.f:1215-1217), so the peer never posts BIND-PAIR-BACK and the main task waits on it without end (src/lib/task-test.f:2534). The case relies on one CPU, where the nap's timer stops the peer through the main task's bind (comment at src/lib/task-test.f:2519), but ON-ONE-CPU pins only on Linux; elsewhere it is execute (src/lib/task-test.f:2294-2297), so on Windows (and macOS) the two binds run on separate CPUs and the main bind's BUSY window meets the peer's unbind within a few hundred rounds. On Linux the pin makes the overlap unlikely, but it is still possible if the main task is preempted inside its bind.

Predates nsyzrrst: nsyzrrst changes neither task.f nor the case. At master b4457364 on PULSAR the traced task-test printed TASK-TEST-BIND-PAIR and parked until the 480 s bound (rc=124).

Reproducer: /tmp/stuart-bindpair/bindpair.f (the case with a round count, timing, a 5 s bound on BACK and the peer's unbind code), run from a Habu tree with hb --load. Linux unpinned: stalled at rounds 354, 16, 5 and 2, each with the peer's unbind throwing -3604. Linux under taskset -c 0: 1000 rounds in 160 ms, three of three. PULSAR at b4457364: rounds ran at about 16 ms each (the Windows timer tick) until round 38 stalled, peer done with throw -3604 from its unbind.

Fix: in BIND-PAIR-STEP, retry the peer's CONTEXT-UNBIND while the main task's transient BUSY rejects it with E-TASK-STATE, so a lost race never ends the peer, and make ON-ONE-CPU pin on Windows too (SetProcessAffinityMask, since a new Windows thread takes the process mask) so the case tests the one-CPU preemption it describes.
