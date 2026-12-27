---
title: End an attached session whose peer fell silent
status: open
priority: 2
issue-type: task
created-at: "2026-12-27T20:08:40.091262+02:00"
---

Problem: after HELLO neither end of a served store has a read deadline or a TCP keepalive (src/lib/db.f), so when the path vanishes without closing, a client's request waits without end and SIGTERM does not end its process in 10 s, and the server keeps the store busy: both measured through a forwarder that stops passing bytes. Acceptance: both ends give the session up within a stated time, the client with DB:E-SESSION; a slow but living peer is never given up. Depends: none. Claim: tim.
