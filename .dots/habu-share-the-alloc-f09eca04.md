---
title: Share the allocator injection test words
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T18:19:14.671684+01:00"
---

Problem (gate-release lane, 2026-12-22): src/lib/net/web-session-test.f and src/lib/net/model-test.f each define allocator-view, >VIEW, HEAP-SAVED and the INJECT words that fail the heap allocator's next allocation. Acceptance: one test module under src/lib/test/ holds them and both tests use it, passing as before. Depends: habu-release-every-model-7d3a9a2b and habu-store-a-model-5560e631 landing (both extend model-test.f). Claim: unassigned.
