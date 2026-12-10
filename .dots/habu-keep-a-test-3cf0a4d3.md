---
title: "Keep a test cluster's runaway statement off the host"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T13:39:04.365184+01:00"
---

Problem: on macOS PROCESS:DATA-LIMIT sets no limit (src/lib/spawn.f DATA-LIMIT: only Linux sets one), so a child a program spawns with a data limit on a Mac can still take the host's memory. Acceptance: on macOS a child spawned with PROCESS:DATA-LIMIT is bounded (src/lib/spawn-test.f TEST-DATA-LIMIT runs there). Depends: a macOS arm64 host agents can reach (the M1 Mac Studio Joel sets up on 2026-12-14). Claim: unassigned.
