---
title: "Remove HTTP's segment, WebSocket queue, model input and token caps"
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:17.923627+01:00"
---

Problem: src/lib/net/http-arena.f:55 MAX-SEGMENTS 8 fails at request time a route the router accepted; src/lib/net/ws.f:187 QUEUE-MAX 4 MiB loses a healthy socket on a larger burst (the stall config already ends a queue that stops moving); src/lib/net/model.f:206 INPUT-MAX 2048 caps Ollama embed calls with four fixed tables (OpenAI's own limit is the provider's to state); src/lib/net/bearer.f:217 TOKEN-MOST 7 KiB rejects tokens a raised HEAD-CAP admits. Acceptance: none remains; each holds what the peer or caller gives within the server's head and body limits; http, websocket, model and bearer tests pass. Census: /tmp/jerry-bugs/caps-C.md (2026-12-22, master da8fa24f; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cap-net
