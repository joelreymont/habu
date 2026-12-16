---
title: Run the pg suites again when a host test server runs
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T15:20:44.851033+01:00"
---

Problem: the pg and pg-share suites (test/gate-stdlib-cases.f) need a PostgreSQL server the host provides (the zen-test cluster, ~/.pg_service.conf habu-test); spark's and neubau's were stopped on 2026-12-16 for the native cutover, and Joel paused the suites (interview 2026-12-16) rather than restart the server or give Habu its own. Acceptance: once a host test server runs (or Joel names another), the false [if] around both suites goes and both pass in a master batch. Depends: none.
