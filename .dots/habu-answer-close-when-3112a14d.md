---
title: Answer close when no parking row is free
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T15:53:01.725376+01:00"
---

Problem: src/lib/net/http.f ANSWER (:441-443) lets an answer say keep-alive, and only after it is sent does PARK-CONNECTION (:528-538) look for one of the PARK-SLOTS (64) parking rows; with none free (or the listener taking no more) it closes the connection the client was told to keep, so a proxy that pooled it fails its next request on it (tim, Maki's Caddy keep-alive change, 2026-12-01: /home/joel/Work/maki/.jj-ws.noindex/tim/.out/notes/habu-park-race.md). Acceptance: an answer says keep-alive only when its connection holds a parking row it will park in; with every row taken the answer says Connection: close and the connection is closed after it; a test with every row taken shows the next keep-alive request answered close while the parked connections stay parked. Depends: none.
