---
title: "CLEAR hands only Cloudflare's cookies"
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T11:54:50.421606+01:00"
---

Problem: src/lib/browser/clearance.f COOKIES+ hands every cookie Chrome holds (Storage.getCookies), so a caller that gives the jar to a session with cookies of its own replaces the session's cookie of the same name with Chrome's anonymous visit's: a signed-in session is signed out (Tender DRC feature review finding 1). Acceptance: CLEAR's jar holds only Cloudflare's own cookies (names starting cf_, __cf or _cf); clearance-test shows a site cookie Chrome got left out. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/clr-jar.
