---
title: Find why a request over 128 KiB of headers never ends
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T21:12:14.750912+01:00"
---

Problem: a CURL request whose header block is over 128 KiB never finishes, on a fresh connection too (lane cookie-retry, 2026-12-13): strace shows two 64 KiB sendto calls and then nothing, the peer having read everything and waiting; the loop waits with libcurl's waitfds and curl_multi_poll (src/lib/net/curl.f), so the cause is libcurl or the loop, not proven. A test (TEST-RETRIED-COOKIES) sizes its header to 96 KiB to stay under it. Acceptance: the cause found from a reproducer and fixed in Habu, or, if libcurl's, shown with a C reproducer against the installed libcurl and the request refused with a fault rather than a hang; a test sends a block over 128 KiB. Depends: none. Claim: agent=stuart-worker workspace=.jj-ws.noindex/big-head
