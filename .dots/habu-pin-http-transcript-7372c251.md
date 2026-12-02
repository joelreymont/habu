---
title: Pin HTTP transcript heads independent of request ids
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T02:56:21.973704+01:00"
---

Problem: src/lib/net/http-test.f WANT-TRANSCRIPT pins Content-Length 53, 74 and 91 for error answers whose bodies carry the request id (r0-N, N counting every request the one-worker server answered before), so a case added or removed earlier in the file changes N's digits and fails TRANSCRIPT-CASE though no head changed. Acceptance: the transcript compares every header the server writes and checks each Content-Length against the body read, and passes whatever number of requests ran before it. Depends: none.
