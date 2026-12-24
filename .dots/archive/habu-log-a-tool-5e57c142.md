---
title: "Log a tool call's arguments without rescanning"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T06:51:27.178028+01:00"
closed-at: "2026-12-24T06:55:20.742846+01:00"
---

Problem: ARGUMENTS-LOGGED (src/lib/net/mcp.f:1609) scans the whole message after the reply to find params.arguments for a debug line, also when debug is off: 0.38 s at 200 MB (carl /tmp/carl-jerry-1224c.md item 2). Acceptance: the debug line uses the arguments' text the dispatch already found, so nothing rescans the message, debug on or off. Depends: none. Claim: unassigned.
