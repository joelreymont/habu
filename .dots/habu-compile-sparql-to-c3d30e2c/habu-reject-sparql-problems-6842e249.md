---
title: Reject SPARQL problems in text order across lookahead
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T19:11:42.521470+01:00"
closed-at: "2026-12-02T21:20:39.273826+01:00"
---

Problem: settled, a rejection reports the first problem in the query's text, whichever stage finds it. SELECT * WHERE { ?s ?p } "abc reports the unclosed string at 1:30, not the parser's problem at the } before it; a lexer rejection inside a prefixed name is reported ahead of that token's undeclared prefix, which starts earlier. Acceptance: both report the earlier problem. Depends: none.
