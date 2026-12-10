---
title: Split src/habu/t0.f into modules
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:15:52.850838+01:00"
---

Problem: src/habu/t0.f is 3709 lines, over the 2,000-line limit the size test (habu-fail-the-suite-44983c28) keeps. Acceptance: split by subject into modules of at most 2,000 lines, no behaviour change (the suite passes before and after; callers' require lines move with it); its entry leaves the size test's list. Depends: habu-fail-the-suite-44983c28. Claim: unassigned.
