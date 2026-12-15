---
title: "Read a non-ASCII host's origin"
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T10:31:09.758645+01:00"
---

Problem: src/lib/uri.f ORIGIN (and SAME-ORIGIN? through it) reads the host as HTTP-AT does, which refuses a host's well-formed non-ASCII UTF-8, while URL-ESCAPE+ accepts it (HTTP-READ-WITH IDN-HOST-LEN). Tender's fetch.f keeps its own host and origin parsing (SCHEME-PORT$, AUTHORITY$, HOST-END) because ORIGIN refuses hosts its fetchers write. Acceptance: ORIGIN reads every URL URL-ESCAPE+ accepts and rejects the rest as HTTP-AT does; a case in src/lib/uri-test.f shows a UTF-8 host's origin and SAME-ORIGIN? on it. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/uri-origin.
