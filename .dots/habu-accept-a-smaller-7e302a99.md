---
title: Accept a smaller query wherever a larger one is accepted
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T04:03:15.178700+01:00"
---

Problem: at master df7c697e emit-test's empty-branches family is rejected at the 1 MiB arena limit at 1570-1600 branches (peak 999424) yet accepted at 1618 (peak 1015808): one request of over 48 KiB lands past the limit, so acceptance does not follow size. Acceptance: the cause named; acceptance is monotonic in the branch count across 1500-1900; no family's largest accepted size falls. Depends: none.
