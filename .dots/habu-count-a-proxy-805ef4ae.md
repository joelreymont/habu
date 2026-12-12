---
title: "Count a proxy's failed handshake as a lost transfer"
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T23:34:03.356946+01:00"
---

Problem: src/lib/net/curl.f CURL:LOST? does not hold libcurl's CURLE_PROXY (97), the code a SOCKS proxy's failed handshake ends with (a relay that cannot reach the site), so a caller takes a relay's outage as the site's answer; Tender's relay (Tender-ask-a-refused-e0ad4f10) may be SOCKS. Acceptance: LOST? holds 97 if libcurl's headers confirm it is CURLE_PROXY; a test with a SOCKS5 listener that answers a failure reply shows LOST? true for the transfer's code. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/proxy-lost
