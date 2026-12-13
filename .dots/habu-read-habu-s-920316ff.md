---
title: "Read Habu's other header parameters with HTTP-PARAM"
status: active
priority: 2
issue-type: task
created-at: "2026-12-13T00:19:46.566541+01:00"
---

Problem: src/lib/content-length.f CONTENT-TYPE (UNQUOTE, FOREIGN?) splits a Content-Type at every ';' and ignores quotes, and src/lib/odata/response.f BOUNDARY-OF (BOUNDARY-PARAM, UNQUOTED) reads a boundary its own way. HTTP-PARAM:VALUE$ needs a vector, which content-length.f, allocating nothing, cannot give, and a charset or a boundary, whose grammar holds no backslash, never needs unescaping. Acceptance: HTTP-PARAM gains RAW$ ( str str -- str ), the value VALUE$ finds as the field writes it, a quoted one without its quotes and with its backslashes, always a slice of the field value; CONTENT-TYPE and BOUNDARY-OF read through it and their own parsing goes, their suites passing. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/param-raw.
