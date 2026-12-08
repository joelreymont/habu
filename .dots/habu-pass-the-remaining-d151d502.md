---
title: Pass the remaining constant shapes typed
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:25:56.123440+01:00"
---

Problem: a constant compared with a native column of an id, decimal, instant, time, date, name or json shape is still written as the shape's in-function of a parameter (src/lib/sparql/emit-triple.f +CONSTANT), converted while PostgreSQL plans; the store description and contract (src/lib/sparql/store.f:20-27) give no lexical form or IRI mapping Habu could test at compile time (hunt of 346e2fd2: urn:zen:N ids are the most frequent constants). Acceptance: measured on Zen's corpus after 346e2fd2 lands, the share of planning these shapes cost; then either each shape whose share warrants it reaches the statement in its column's type with answers and rejections unchanged, or the dot closes with the measurement. Depends: 346e2fd2.
