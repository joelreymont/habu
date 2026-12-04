---
title: Serve each HTTP connection on a task of its own
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:03.877521+01:00"
---

Problem: HTTP serves through a fixed crew (HTTP:MAX-WORKERS, WORKER-SLOT tables in http-arena/request/response, parking), WS caps sockets and calls (E-WS-LIMIT), MCP holds calls in MAX-HELD rows, and per-worker tables in MCP, BEARER, web-session, test-issuer and test-model are indexed by WORKER-SLOT. Acceptance: each accepted connection runs on a task of its own for its life; BACKLOG $7FFFFFFF; HTTP:MAX-WORKERS, WORKER-SLOT, the config's workers, ON-WORKER-START/EXIT, SUBMIT, QUEUED, ENDED-TASKS, TASK-TOTAL, WS-CONFIG's sockets and calls, E-WS-LIMIT, MCP:HOLD and FINISH are gone; E-HTTP-WORKERS is E-HTTP-IDLE (-9342); HttpServe, WsSocket, WebSession and McpClient specs pass TLC; the http, websocket, mcp, web-session and bearer tests pass; under ulimit -Sn 1024 an HTTP server holds 2000 connections at once; consumers notified before the install. Depends: none. Claim: unassigned.
