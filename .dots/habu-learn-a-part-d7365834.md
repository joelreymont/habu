---
title: "Learn a part's stores without copying data"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.412353+01:00"
---

Problem: src/habu/linker.f:2463 COPY-BELOW (per part, :5373, :5469), :2509 CHECK-EARLIER, :2594 COMPARE-RANGE copy and compare every earlier cell and record per compiled part, quadratic in program size: 13.7% of a cold Maki build, ~9% of a cold engine build; the copy buffer is unmapped and mapped per part (:2464-2465). Acceptance: a part's stores into earlier data found without copying all of it (first-write page copy or marked stores); cold Maki and engine builds measured before/after; warm==cold. Depends: none. Claim: unassigned.
