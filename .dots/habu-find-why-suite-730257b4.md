---
title: Find why suite rows stall with no CPU under load
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:08:52.405357+01:00"
---

Problem: test/gate-pool.f starts every row (GT-POOL-START, called per row from SUITE-HB-RUN, test/gate-stdlib-lib.f:75) before it reads any row's output; its first pass reads at most 4 KiB per stream per row (GT-POOL-READ-STREAM, GT-POOL-CHUNK-CAP) and retires every exited row, removing scratch, before it prints WAIT lines. Past the user's pipe-user-pages-soft limit the kernel makes new pipes 8 KiB, so rows writing more block in pipe_write for 12-15 s (prof-rewind, name-length, gate-dictionary, type-ctor in a loaded run), their WAIT clocks running, and exited rows wait unseen. Acceptance: no row ever waits on the runner to read its output or notice its exit, under load and with hundreds of rows; WAIT lines report each row's own time; spec/GatePool.tla describes the new machine and TLC checks it (run only on norbert's yes). Depends: none. Claim: unassigned.
