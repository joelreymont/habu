---
title: Share one growable-table design across CURL, AIO and PG
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:04.846382+01:00"
---

Problem: curl.f and aio.f grow their tables differently (a lock, CAS-appended chunks) and PG adds a third private copy (ncD2 T4). Acceptance: a design for one shared grow-only table, its public words named, and the three callers moved onto it. Depends: Grow PG's registry and readers without a configured count. Claim: unassigned.
