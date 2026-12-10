---
title: Find what breaks a shared model connection
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T15:14:20.073392+01:00"
---

Problem: on 2026-12-10 prod1's Zen lost four HTTP/2 connections to the model provider under many parallel streams (10:42:52, 14:03:18, 14:03:52 and 14:04:56 UTC; 17, 33, 26 and 72 calls), one transfer ending in curl 56 and the rest in curl 55 with errno 0, as after a corrupt TLS record or a fatal alert. None in the 5 days before, though more calls ran at once then. src/lib/net/curl.f's loop runs curl_multi_perform without CURL-LOCK since cca216e5 (2026-12-09). Acceptance: the cause shown by a reproducer or by libcurl's own message in prod1's log, and fixed there, or reported to the provider when it is theirs. Depends: none. Claim: agent=phil lane curlrace.
