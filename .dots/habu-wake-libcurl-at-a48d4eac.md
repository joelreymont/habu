---
title: Wake libcurl at least once a second while a transfer runs
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T21:22:14.950791+01:00"
---

Problem: CURL's loop (src/lib/net/curl.f, POLL-MS and the polls that use it) waits up to $7FFFFFFF ms, on the belief that libcurl shortens the wait for its own timers; libcurl's TFTP code sets no timer for its resend, and libcurl's curl_multi_timeout documents that a -1 answer still needs perform called within a few seconds, so a lost first TFTP request leaves the transfer waiting for good: curl-test's UDP case hung once (lane cookie-retry), and an injected loss hangs it every time (/tmp/stuart/udp-hang/probe.f). Acceptance: while any transfer is in flight the loop waits at most 1000 ms, as libcurl's easy interface does; an idle loop keeps its wait; the comment says why; a case drops the first TFTP request and the transfer still ends. Depends: none. Claim: agent=stuart-worker workspace=.jj-ws.noindex/loop-wake
