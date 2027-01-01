---
title: Drop an HTTP client that stops reading
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T20:52:42.937320+01:00"
closed-at: "2027-01-01T21:58:39.623716+01:00"
---

Problem: TCP4:WRITE waits as long as its peer keeps the connection and reads nothing, so a client that asks for a large answer and stops reading holds its connection's task, and with HTTP:WRITE the handler and what it holds, until the server stops. src/lib/net/ws.f already drops a peer that makes no progress at its stall wait. Acceptance: http.f does the same by the same measure of progress, the access line saying so; whether the wait's length is a limit Joel must approve is settled first. Depends: none. Claim: unassigned.
