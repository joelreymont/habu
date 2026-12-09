---
title: "Let an app link a user's account on a second OAuth server"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T10:56:16.127256+01:00"
---

Problem: sapd writes to SAP as the signed-in user or as a pre-defined user; SAP's server speaks OAuth 2.0 authorization code with PKCE and issues no ID token, and Habu has only WEB-SESSION's sign-in (src/lib/net/web-session.f). Acceptance: a Habu library links a key's account through the server's sign-in, keeps its tokens sealed, renews them with one renewal at a time, drops them on request or when renewal is rejected; its machine has a TLA+ spec TLC checks; tested against a local issuer. Depends: none. Claim: unassigned.
