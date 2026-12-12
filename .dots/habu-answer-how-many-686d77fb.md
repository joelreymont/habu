---
title: Answer how many cookies a transfer sent
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T20:15:57.742254+01:00"
---

Problem: src/lib/net/curl.f answers the whole cookie jar (COOKIES+) but not the Cookie header a transfer itself sent; libcurl picks cookies by domain, path, secure flag and expiry, so a caller (Tender's fetch attempt line, which counts the jar) cannot say how many cookies went with the request a site refused. Acceptance: a public CURL word answers how many cookie pairs the handle's last transfer's own request headers carried, read from libcurl's outgoing headers (CURLOPT_DEBUGFUNCTION, CURLINFO_HEADER_OUT) and keeping no value; curl-test shows 0 for a request to a path the jar's cookie does not match and the right count for one it does, across a redirect the count is the last request's. Depends: none. Claim: agent=stuart-worker workspace=.jj-ws.noindex/sent-cookies.
