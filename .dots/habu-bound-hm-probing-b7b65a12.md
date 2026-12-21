---
title: Bound HM probing over caller-chosen integer keys
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T04:36:40.548527+01:00"
---

Problem: Habu's HM hashes integer keys with no secret (src/lib/hm.f), and Zen probes caller-supplied node ids with it (Zen get.f HANDLE-INDEX, and a request's node set in carl's get.f lane); ids crafted to collide could make one request's probing quadratic (carl's review, unconfirmed). Not known: whether Zen admits only ids of existing records, and whether request size limits bound the cost. Acceptance: a measurement on HM with colliding integer keys at the largest node set a request may carry, and either a keyed integer hash in HM (seeded per process) with a test that colliding inputs stay linear, or the bound that makes it harmless stated beside HM's hash. Depends: none. Claim: unassigned.
