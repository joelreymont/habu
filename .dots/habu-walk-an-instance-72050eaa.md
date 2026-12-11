---
title: "Walk an instance's mapped tails once per shape"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T13:14:29.038229+01:00"
---

Problem: after the lazy-copy and one-sided-wait changes, checking cost is polynomial but still grows faster than the copies opened: from 16 to 40 levels RUN2's opens grow 6.5x and its time 22x, TK2 6.4x and 20x (twins stack, /tmp/jb-tw6/time-r.log); the remaining cost is instance walks over terms with mapped tails, which walk deep stored rows again once per walk (RENEWS? and RENEW*, src/core/checker.f). Acceptance: from 16 to 40 levels, RUN2's and TK2's time grows no faster than their opens; every verdict and message unchanged on the 9000 generated programs, the width family and p1. Depends: none. Claim: unassigned.
