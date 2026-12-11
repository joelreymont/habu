---
title: "Let BEARER:APP! forget a stopped server's app ids"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T05:54:41.412593+01:00"
---

Problem: BEARER:APP! adds app ids on every start, as ORIGIN! did before MCP:RESET (found 12-11 in Tender's lane 18860c96), so a server started again in one process keeps admitting an app id its settings no longer name. Acceptance: a reset clears the app ids, refused while serving, with a test that a dropped id is refused after a restart. Depends: none. Claim: unassigned.
