---
title: "Reject a SPARQL query's whole-text problems in text order"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T19:11:42.509079+01:00"
closed-at: "2026-12-02T21:20:39.254756+01:00"
---

Problem: settled, a rejection reports the first problem in the query's text, whichever stage finds it. src/lib/sparql/lex.f CODEPOINT-ESCAPES rejects a bad \u or \U escape before the parser reads the text before it, and the 16,384-character limit rejects before parsing, so an earlier problem goes unreported. Acceptance: a problem before a bad escape or before the first character past the limit is reported ahead of it; the escape's and the length's rejections keep their place and text. Depends: none.
