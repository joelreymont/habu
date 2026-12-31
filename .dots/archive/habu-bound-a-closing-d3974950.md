---
title: Bound a closing WebSocket whose peer keeps sending
status: closed
priority: 2
issue-type: task
created-at: "2026-12-30T17:32:19.121057+01:00"
closed-at: "2026-12-31T14:05:43.432753+01:00"
---

Problem: src/lib/net/ws.f gives a closing socket's peer the whole close wait again each time its read is armed (EXTEND-CLOSE :593, from READ-AGAIN :600), and a message's call ending arms it (MESSAGE-ENDED :800), so a peer that answers no close but keeps sending messages holds the socket, its mapping and its descriptor for as long as it likes. Acceptance: a socket that has sent its close ends under 1006 once its peer has had the close wait with its read armed, whatever it sent meanwhile; time its read was not armed, as while a handler runs, still does not count; a test shows both. Depends: none. Claim: unassigned.
