---
title: "Write no expression PostgreSQL's parser cannot hold"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:06:56.333862+01:00"
---

Problem: a lane's notes (/tmp/carl-srun/srun-handoff.md) record that the concat family at 5,428, the size emit-test.f lists as accepted, fails in PostgreSQL's parser with 'memory exhausted' (its grammar stack), so the compiler hands PostgreSQL SQL it cannot parse; not reproduced. Acceptance: reproduced or refuted on zen-test; where it fails, no accepted statement nests an expression deeper than PostgreSQL's parser holds, the compile writing a flat form or rejecting at the query's position; a test runs PostgreSQL on the largest accepted member. Depends: none. Claim: unassigned.
