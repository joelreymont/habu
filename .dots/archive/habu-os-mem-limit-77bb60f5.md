---
title: "OS-MEMORY:LIMIT answers on macOS"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T19:28:22.926465+01:00"
closed-at: "2026-12-23T19:59:44.000000+01:00"
close-reason: "Answer OS-MEMORY:LIMIT on macOS"
---

Problem: OS-MEMORY:LIMIT throws E-LIMIT on macOS (src/lib/os-memory.f:30-32); Zen's CHAIN asks it on every reading (carl, /tmp/carl-jerry-limit.md). Acceptance: on macOS it answers the machine's memory (sysconf _SC_PHYS_PAGES times the page size, the constant checked in Apple's unistd.h), as Linux answers with no cgroup limit; Linux unchanged; macOS proved by cross-build (no Mac reachable, Joel 2026-12-23). Depends: none. Claim: unassigned.
