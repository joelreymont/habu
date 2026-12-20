---
title: "Bind Habu's HTTP server before its settings close"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T00:48:56.530909+01:00"
---

Problem (Maki's store-move review, 2026-12-21, finding 10): BEARER and TEST-ISSUER reject settings while HTTP runs (src/lib/net/bearer.f:998), so a server on port 0 that needs its own origin in its settings (Maki's tools/test-zen.f:95-102) binds port 0, stops, and binds the learned port again, and another process can take the port in between. Acceptance: HTTP binds (and answers its port) before it serves, so settings that name the origin are stated between bind and serve, with no second bind; a test that the learned port is never released. Depends: none. Claim: unassigned.
