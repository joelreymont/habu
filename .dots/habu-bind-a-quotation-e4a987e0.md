---
title: "Bind a quotation's body to its declared types"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T21:13:04.991427+01:00"
---

Problem: `variable F  F [: ( ^u16 -- ) 5 swap ! ;] execute` is accepted, though a raw cell's address may not meet a ^u16 input, while a named ( ^u16 -- ) word given F is rejected (/home/joel/carl-briefs/zen-load/bf2-report.txt, 'Found outside the lane' 3). Cause unknown (hunt: bfq.md). Acceptance: a quotation's declared stack effect binds its body and its caller as a named word's does; the reproducer rejected with the raw-cell rejection's text. Depends: none.
