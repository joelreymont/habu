---
title: "Keep a test cluster's runaway statement off the host"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T13:39:04.365184+01:00"
---

Problem: test/db/pg-cluster.f starts PostgreSQL with no memory ceiling; on 2026-12-04 one planning statement in src/lib/sparql-test.f (nested BIND chain on an nx lane) grew its backend to 97 GB and the kernel's OOM killer took it and six maki processes of another agent (journalctl -k 13:27-13:31). Acceptance: a test cluster's backend that allocates past a bound fails its statement with PostgreSQL's out-of-memory error and the test reports it, while the host and other processes are untouched; shown by a statement that allocates without bound. Depends: none. Claim: unassigned.
