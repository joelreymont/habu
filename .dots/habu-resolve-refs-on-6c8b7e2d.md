---
title: Resolve references on hosts that are not ASCII
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T22:42:18.113226+01:00"
---

Problem: URI:RESOLVE reads hosts with HOST-LEN (PIECES via HTTP-END, NETWORK), so it throws E-URI-HOST for a well-formed UTF-8 host that URL-ESCAPE+ (IDN-HOST-LEN) keeps: a relative reference on a page served from such a host, or an absolute one naming it, fails, and with it SCRAPE's LOCATION$ and RESOLVE$ and HTML:FORM-REQUEST's action (review of fb5020ad). Acceptance: RESOLVE reads hosts as URL-ESCAPE+ does, well-formed UTF-8 kept and ill-formed still E-URI-HOST; uri-test.f cases for a relative reference on a non-ASCII base and an absolute non-ASCII reference. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/uri-idn.
