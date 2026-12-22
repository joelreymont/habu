---
title: Keep descriptors for requests already running
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T19:02:40.301688+01:00"
---

Problem: HTTP's listener accepts until the process has no descriptor left (src/lib/http.f, START-CONNECTION about :829); the accept itself then waits as it should (:848), but a request already running finds none for its own files and answers 500. Each connection holds three (the socket, its task's epoll and eventfd, src/lib/task.f:554). Seen in Maki at 964 views under a limit of 3,000 (its tim/.out/lane manyviews-report.md); its views no longer have a count of their own, so long-lived ones can reach the bound, about 21,800 at LimitNOFILE=65536. Acceptance: at the descriptor bound only new connections wait or close; requests already running, and new ones on open connections, are answered; no fixed count of connections. The number it needs is what one request opens at once, not yet measured; a configuration word for it goes to Joel by name first. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-fdbound (cause and measure first).
