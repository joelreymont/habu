---
title: Find why the pg suite ran out of server connections
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T13:55:53.508728+01:00"
---

Problem: a full suite run on spark failed the pg suite with the server's 53300 too many clients on the shared zen-test cluster and passed on rerun (T0 fold lane, /tmp/jb-t0fold); a failure that passes on rerun has a cause: Habu's pg tests holding connections past their test, the suite's concurrency opening more than the cluster allows, or other agents' load on the shared cluster. Acceptance: the cause shown from the server's connection counts at the failure (pg_stat_activity by application and user, max_connections) and the suite's own connection lifetimes; a Habu cause fixed at its source with a test where one can catch it again; a cause in another owner's load sent to that owner with the numbers. Depends: none.
