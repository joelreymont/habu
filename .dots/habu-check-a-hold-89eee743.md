---
title: "Check a hold frame's escape without rescanning"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T17:14:03.241545+01:00"
---

Problem: HOLD-ESCAPE? scans the trail since each hold frame's mark (src/core/checker.f, HOLD-ESCAPE?): RUN2 from 16 to 64 levels grows 19.9x while its opens grow 16.6x; HOLD-ESCAPE? is 46% of RUN2 at 64 levels and grows 36x, HOLD-CLOSE 40x. Acceptance: RUN2's and TK2's time from 16 to 64 levels grows no faster than their opens; every verdict and message unchanged on the 9351 programs (the 9000 generated, the width family and p1). Depends: none.
