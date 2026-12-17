---
title: Run the CLONE_VFORK spawn-fds on an x86-64 Linux host
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T16:00:43.982230+01:00"
---

Problem: src/os/linux-x86-64/rows.f SPAWN-FDS, and the words it emits (SPAWN-MAP-STACK, SPAWN-BLOCK-ALL, SPAWN-CLONE, SPAWN-DEFAULTS, SPAWN-CHILD-MASK, SPAWN-FDS-CHILD, SPAWN-FDS-REPORTED), the x86-64 twin of src/habu/habu1.f LINUX-SPAWN-FDS that spawns a child sharing this process's memory, have only been assembled on an arm64 host and never run. No engine with this spawn is installed on an x86-64 host until this dot closes. Acceptance: on an x86-64 Linux host, a candidate built from the tree passes bin/hb --load test/run.f -- x86-64-kernel-syscalls spawn stdlib-process-fixtures: test/x86-64-kernel-syscalls.f's spawn-fds, spawn-fds-fail and spawn-fds-ebadf rows, src/lib/spawn-test.f (its case 'a spawn leaves this process's memory unshared' included) and src/lib/process-test.f. Depends: none. Claim: unassigned.
