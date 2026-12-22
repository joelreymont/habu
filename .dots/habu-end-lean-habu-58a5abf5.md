---
title: "End lean-habu's fixture build on its exit, not a timer"
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T20:16:27.454758+01:00"
---

Problem: lean-habu test/check-data-frame-transfer.py gives its fixture build a 30 s timeout; on spark at load 87 it raised TimeoutExpired on a build that finishes in 23.6 s (2026-12-22). Joel 2026-12-22: no clock decides whether a test or build passes. Acceptance: no timer in lean-habu's test scripts ends a build or check (rg -n 'timeout' test/ in lean-habu finds none that ends one); --qualify-zen passes. Depends: none. Claim: agent=jerry (with the mapped spill's lean-habu commit).
