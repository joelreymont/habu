---
title: Copy bytes without a loop turn per cell
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T03:23:46.522444+01:00"
---

Problem: src/core/bytes.f BYTE-COPY-LEN copies one cell per turn of a checked Habu loop; in a cold engine build's profile it is the third-largest word by self samples (3,753 of 127,018, 2.9 percent). Acceptance: a block copy runs as native code per block on every target, keeping BYTE-COPY-LEN's forward-overlap meaning, with the cold engine build's profile before and after. Depends: none. Claim: unassigned.
