---
title: Let the MCP client send any request
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T19:05:47.696035+01:00"
---

Problem: MCP's client (src/lib/net/mcp.f) builds only tools/list, tools/call and resources/read (LIST-REQUEST, CALL-REQUEST, READ-REQUEST), so a client cannot send events/subscribe or events/unsubscribe; Tender must subscribe to Zen's work.ended (Tender dot Tender-learn-zen-s-96698ba3) and may not speak MCP itself. Settled (lead, 11 Dec, told to Joel): one public word MCP:REQUEST ( client str str ms -- str ), method, params JSON text and deadline in, the result's JSON text out, borrowed as CALL's. Acceptance: a test sends a method other than the three to a test MCP server and reads its result; an error reply throws as CALL's does. Depends: none. Claim: unassigned (an unlanded draft is change prouwzkv, "Let the MCP client send any method").
