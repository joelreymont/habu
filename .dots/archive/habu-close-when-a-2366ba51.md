---
title: "Close when a handler's answer says close"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T08:07:50.522651+01:00"
closed-at: "2026-12-24T08:11:18.594067+01:00"
---

Problem: HTTP:HEADER! (src/lib/net/http-response.f:278-291) appends a handler's Connection: close to the head as any header, and CONNECTION-HEADER (:162-169) then writes the server's own Connection: keep-alive and Keep-Alive beside it, so the answer carries both and the server keeps a connection its answer said it would close (mark 2026-12-24; libcurl takes the close). Acceptance: a handler's Connection listing close yields one Connection line, close, no Keep-Alive line, and the server closes after that answer; other headers unchanged. Depends: none. Claim: unassigned.
