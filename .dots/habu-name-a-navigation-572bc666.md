---
title: Name a navigation Chrome could not load
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T11:54:50.563569+01:00"
---

Problem: src/lib/browser/clearance.f REFUSED throws CHROME:E-COMMAND when Page.navigate states an error (a network failure), the code a crash or a rejected command throws, so a caller cannot tell the site's outage from Chrome's own fault (Tender DRC feature review finding 2). Acceptance: a public CHROME:E-NAVIGATE, thrown by REFUSED in place of E-COMMAND; clearance-test shows it for an address that refuses connections. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/clr-nav.
