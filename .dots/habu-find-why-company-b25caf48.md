---
title: Find why company 142 walks dates backward
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:35:37.454406+01:00"
---

Problem: with Zen 4137c6fc's one fact source, zq-company line 142 on carl_load36 tests o_kind = 4 in the same scan as its date (p=767082); the quad_shown MCV statistic estimates 1 row (actual 15), and the plan walks backward through quad_or at 1 estimated row a probe (actual 2.2 to 18.1): 64,006 buffers against master's 16,084. Whether the o_kind test is needed beside the date's own condition, and where it comes from, is not known. Acceptance: the cause found and fixed at its source; that query at most master's buffers; answers unchanged; no corpus query slower. Depends: none.
