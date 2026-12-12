---
title: "Read Habu's other header parameters with HTTP-PARAM"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T00:19:46.566541+01:00"
---

Problem: src/lib/content-length.f CONTENT-TYPE (UNQUOTE, FOREIGN?) splits a Content-Type at every ';' and ignores quotes, and src/lib/odata/response.f BOUNDARY-PARAM/BOUNDARY-OF (UNQUOTED) read a boundary their own way; HTTP-PARAM:VALUE$ (habu-read-a-param-d8b0655c) reads parameters once. Acceptance: both read through VALUE$ and their own parsing goes, their suites passing. Depends: habu-read-a-param-d8b0655c landed. Claim: unassigned.
