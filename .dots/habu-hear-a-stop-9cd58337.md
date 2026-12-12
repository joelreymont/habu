---
title: Hear a stop during a model call
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T20:58:16.144196+01:00"
---

Problem: a program that runs children and answers stops (src/lib/signal.f CATCH-STOPS) hears a stop only in a capture's poll (src/lib/process.f STOP-FD, STOP); a model call waits on a semaphore (src/lib/net/model.f MODEL-CALL:GATE, TASK:WAIT-SEM) behind libcurl's loop (src/lib/net/curl.f curl_multi_poll), and nothing there hears it, so a program that catches stops cannot end promptly during a model turn and one that does not leaves its children running. Seen in Tender: a fetcher build stopped by SIGTERM leaves its trial fetching from the site (reproduced 12-12, dot Tender-end-a-stopped-f5dc8738). Acceptance: a program answering stops hears one while it waits on a model call (and on any CURL transfer, if that is where the wait belongs), the stop runs on the waiting task as a capture's does, and a test shows a stop sent during a call ends it within a second. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stop-wait
