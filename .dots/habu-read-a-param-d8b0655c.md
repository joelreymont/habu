---
title: Read a parameter of an HTTP header value
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T23:19:13.619967+01:00"
---

Problem: Habu has no reader of a header field's parameters (RFC 9110 5.6.6, quoted strings 5.6.4), so Tender keeps two that disagree on a ';' inside a quoted value (tenderd/runner.f PARAM$ for Content-Disposition's filename and Content-Type's charset; tenderd/scrape/shown.f CHARSET-OF$), and its fetcher builder needs a third. Acceptance: one public word answers the named parameter of a header value, quoted strings unescaped, the name matched without case, empty when absent; a test covers quoted ';', escapes, case, absence and a bare token. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/http-param
