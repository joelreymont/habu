---
title: Answer how fast each CPU of the host is
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T18:41:24.396126+01:00"
---

Problem: a host whose CPUs differ in speed states each one's capacity (Linux: /sys/devices/system/cpu/cpuN/cpu_capacity, 1024 for the fastest), and OS-CPU does not read it, so Maki's run queue reads the file itself to keep timed runs on the fast CPUs (maki tools/slot.f, SPEED). Acceptance: OS-CPU answers one CPU's stated capacity, or that the host states none, on every OS it covers; Maki's SPEED goes. Its public name goes to Joel before the code lands. Depends: none. Claim: unassigned.
