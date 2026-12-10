---
title: "Name the token URL in bearer's answer log"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T20:52:46.768230+01:00"
---

Problem: src/lib/net/bearer.f ANSWERED logs "token request answered <status>: <body>" without the token URL it sent the request to, so a reply from the loopback test issuer (which copies Entra's error bodies) reads as a live call to Entra; Tender's zen-client-test log looked like a call to login.microsoftonline.com (entra-leak lane, 2026-12-10). Acceptance: the line names the URL the request went to; a test shows it. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/bearer-url.
