---
title: "Count a retried request's cookies alone"
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T20:46:14.823480+01:00"
---

Problem: src/lib/net/curl.f SENT-COOKIES counts the Cookie pairs of the outgoing header block through DEBUG-SEEN's scan (SCAN-BYTE, COOKIE-SCAN), which sets the count to 0 only at a block's first byte after a block's blank line (SCAN-ENDED). When libcurl sends part of a header block, the send fails and it retries the request on a fresh connection, the scan is mid-line, so the retry's pairs are added to the cut block's and the count is too high. Acceptance: SENT-COOKIES answers only the pairs of the request libcurl last sent, a retried one included; the scan starts afresh as each request starts (libcurl's prereq callback runs before every request), with a case showing it where one is cheap. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/cookie-retry
