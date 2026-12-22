---
title: Remove a curl handle outside CURL-LOCK
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T16:31:44.343312+01:00"
closed-at: "2026-12-22T18:10:53.750148+01:00"
---

Problem (norbert's ruling 5, assessed 2026-12-22): model.f's GATE sections wait only on memory and on CURL-LOCK, which curl.f's loop holds across curl_multi_remove_handle (REMOVE-ONE, src/lib/net/curl.f:2470, from CANCEL-RUN and FINISH). A libcurl older than the pinned 8.24 (macOS's system libcurl; the host's 8.5.0 measured 5.5 s) joins a resolving transfer's resolver thread there, so a cancel during a DNS stall holds CURL-LOCK for the resolver's timeout, and with it every task in CURL:STREAM-START or CURL:CANCEL, the model call's GATE that task holds, and a halted task waiting for that gate. Acceptance: no libcurl call that can wait on a resolver runs under CURL-LOCK; with the host's libcurl 8.5.0 and a stalled resolver, a transfer start while a resolving transfer is removed ends at once. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-curlunlock.
