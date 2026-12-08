---
title: Reject control bytes in an HTTP request target
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T11:34:11.430273+01:00"
---

Problem: the request parser's TARGET-OK? (src/lib/net/http-request.f:385-388) accepts control bytes, bare CR and LF included, in a request target, so a handler that logs or echoes the target carries them on. RFC 9112 3.2 allows only URI bytes there. Acceptance: a request whose target holds a byte below $21 or above $7E is answered 400 before any handler runs, as a test in src/lib/net/http-test.f; targets with only URI bytes parse as before. Depends: none. Claim: unassigned.
