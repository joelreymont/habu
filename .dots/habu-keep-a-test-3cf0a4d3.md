---
title: "Keep a test cluster's runaway statement off the host"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T13:39:04.365184+01:00"
---

Problem: on macOS PROCESS:DATA-LIMIT sets no limit (src/lib/spawn.f DATA-LIMIT: only Linux sets one), so a test cluster's runaway backend on a Mac (test/db/pg-cluster.f DATA-LIMIT) can still take the host's memory, as one planning statement in src/lib/sparql-test.f took 97 GB on Linux before the limit. Acceptance: on macOS a child spawned with PROCESS:DATA-LIMIT is bounded (src/lib/spawn-test.f TEST-DATA-LIMIT runs there) and src/lib/pg-test.f OUT-OF-MEMORY-CASES passes there. Depends: a macOS arm64 host agents can reach (the M1 Mac Studio Joel sets up on 2026-12-14). Claim: unassigned.
