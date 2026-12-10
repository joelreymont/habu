---
title: Split src/lib/net/mcp.f into modules
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:15:53.002661+01:00"
---

Problem: src/lib/net/mcp.f is 2726 lines, over the 2,000-line limit the size test (habu-fail-the-suite-44983c28) keeps. Acceptance: split by subject into modules of at most 2,000 lines, no behaviour change (the suite passes before and after; callers' require lines move with it); its entry leaves the size test's list. Depends: habu-fail-the-suite-44983c28. Claim: unassigned.
