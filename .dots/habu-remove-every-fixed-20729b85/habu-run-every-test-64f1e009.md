---
title: Run every test row at once
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:04.764322+01:00"
---

Problem: test/gate-pool.f runs at most GT-POOL-MAX rows (6 or 8 by default) and src/lib/test/suite.f registers at most 1024 items (ITEM-MAX), 32 groups (GROUP-MAX) and $10000 bytes of all items' arguments (ARG-CAP); src/lib/test/runner.f keeps at most 256 failures (GT-FAIL-MAX). Acceptance: rows start when started, the soft descriptor limit raised to the hard one, a failed start red with its errno; items, groups, arguments and failures in growing vectors; the full suite passes uncapped; GatePool passes TLC; dot habu-limit-test-processes-bb537fa9 closed as contrary to AGENTS.md. Depends: none. Claim: unassigned.
