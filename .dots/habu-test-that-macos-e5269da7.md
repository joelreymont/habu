---
title: Test the macOS memory and port calls on a Mac
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:44:13.250653+01:00"
---

Problem: nothing reads Mach port references, so a reintroduced task_self_trap in src/lib/os-task/posix.f SEM-INIT/SEM-DESTROY or a host port kept by OS-MEMORY:AVAILABLE on macOS would go unseen; no Mac is reachable to run such a test. Acceptance: on macOS an os-task case and an os-memory case compare mach_port_get_refs of the task port (and the host port) before and after N calls and see no change, and src/lib/os-memory-test.f passes (AVAILABLE answered from host_statistics64, within LIMIT), run on a Mac. Depends: a reachable Mac. Claim: unassigned.
