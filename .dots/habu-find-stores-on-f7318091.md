---
title: Find stores on macOS without walking all data
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T10:53:52.429219+01:00"
---

Problem: src/lib/os-memory.f:395 TOUCHED+ answers the whole range as one run on macOS, so src/habu/linker.f COPY-BELOW and FIND-STORES copy and compare every byte below each compiled part there, and DATA+'s ZEROS? reads a zero buffer in full; the Linux design for dot habu-learn-a-part-d7365834 leaves macOS at this cost. Acceptance: on macOS arm64 a part's stores into earlier data are found at a cost that does not grow with the data below it, finding every store FIND-STORES finds today, warm equal to cold. Depends: a reachable Mac. Claim: unassigned.
