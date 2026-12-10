---
title: Find why pg-pool-test runs out of connections for its role
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T00:14:57.493874+01:00"
---

Problem: src/lib/pg-pool-test.f:713 failed PG:E-CONNECT, 'FATAL 53300: too many connections for role habu_pool_full', in a full suite on spark while other full suites ran on the one test server; the role's name is fixed, so concurrent runs may share its connection limit (inferred, not shown). Acceptance: the cause named with a reproducer, and the test fixed there so concurrent suite runs on one server do not meet each other. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/pg-role.
