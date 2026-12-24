---
title: End a request body on silence, not a clock
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T06:48:02.847630+01:00"
closed-at: "2026-12-24T07:02:20.251976+01:00"
---

Problem: Habu's HTTP server ends a request body by an absolute deadline (HTTP:BODY-TIMEOUT!, src/lib/net/http.f:1773; BODY-DEADLINE src/lib/net/http-request.f:985; without the setting the body shares the request's absolute deadline), so an honest client on a slow line is cut mid-body; and a handler's body read cut short gets no answer, only a closed connection (carl /tmp/carl-jerry-1224b.md; Zen sets it at src/server/server.f:720). Acceptance: a body's deadline is renewed by each read that brings bytes, with or without BODY-TIMEOUT!; the head's deadline stays absolute; a handler's body read ended by its deadline is answered 408 before the connection closes, when nothing was sent yet. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/jb-bodyidle.
