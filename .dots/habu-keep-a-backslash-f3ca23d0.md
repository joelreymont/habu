---
title: Keep a backslash before other bytes in a quoted parameter
status: active
priority: 2
issue-type: task
created-at: "2026-12-13T01:15:06.642071+01:00"
---

Problem: src/lib/net/http-param.f UNESCAPED reads every backslash in a quoted value as an escape (RFC 9110 5.6.4), so a server that sends a Windows path unescaped, filename="T:\a\b\c.docx", gives T:abc.docx; Tender's fetcher expects c.docx (test/tenderd/fetch-test.f SERVED-NAME-CASE). Firefox reads a backslash as an escape only before a quote or a backslash. Acceptance: VALUE$ unescapes only \" and \\, keeping any other backslash; the test's T: case answers the path with its backslashes. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/param-slash
