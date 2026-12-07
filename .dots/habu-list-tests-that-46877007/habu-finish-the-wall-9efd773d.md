---
title: Finish the wall-time census
status: closed
priority: 2
issue-type: task
created-at: "2026-12-07T14:30:00.699349+01:00"
closed-at: "2026-12-07T14:41:53.331256+01:00"
---

Problem: the census /tmp/jerry-kai/walltime-census.md did not sweep library timeouts the test asserts against in process-command-test, process-env-test, process-tree-test, process-argv-test, process-cwd-test, serial-test, mcp-test's CLIENT-* limits, test/db/pg-cluster.f, test/process-pty-tty-smoke.f and tools/hb-cli-contracts-test.f. Acceptance: those files' wall-time upper bounds listed as the census lists them. Depends: none. Claim: unassigned.
