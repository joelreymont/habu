---
title: "Find why process-cpu's spinning child failed under load"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T23:47:09.732271+01:00"
---

Problem: src/lib/process-cpu-test.f SPINS ('a spinning child's time rises') failed once in a full suite at load 107-113 on 20 cores and passed alone. Acceptance: its root cause named with a reproducer, and the test or the code fixed at that cause so it holds under that load. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/cpu-spin.
