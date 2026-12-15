---
title: Drain an over-cap upload before its 413
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T01:49:01.654577+01:00"
---

Problem: CHECK-BODY (src/lib/net/http.f) answers 413 at once to a body whose declared length is over the cap, so Chromium over HTTP/3 behind Caddy never reads it and the upload hangs (hunt /tmp/kzi/upref2; review of 7dd5038e). Acceptance: an over-cap body is read and dropped within the body deadline before its 413, which still closes the connection; a test shows nothing is sent before the body ends or the deadline passes. Depends: none. Claim: unassigned.
