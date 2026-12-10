---
title: "Drop a typed POST's Content-Type on the next GET"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T21:23:12.844024+01:00"
---

Problem: src/lib/net/curl.f has no per-request content type: a caller types a POST by adding a Content-Type line with CURL:HEADER+, which stays on the handle, so every later GET! on that handle sends it and a second typed POST sends two. Tender's site sessions (tenderd/scrape/fetch.f TYPE-SESSION) hit this; artifik and osce close their session before their files step because of it. jerry (Habu owner, 2026-12-10): yes to a slot curl.f owns, CURL:TYPE! for the next request, that GET! drops with the body; caller headers untouched; existing POST words unchanged. Acceptance: a typed POST then GET! on one handle sends a GET with no Content-Type and no Content-Length; two typed POSTs on one handle send one Content-Type each; headers added with HEADER+ stay. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/curl-type.
