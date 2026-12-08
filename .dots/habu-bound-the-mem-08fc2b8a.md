---
title: Bound the memory a SPARQL parse maps
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:52:16.929809+01:00"
---

Problem: src/lib/sparql/syntax.f MOST-MAPPED bounds what a query's arena maps while the query compiles, not while it parses: BASE with 2,000 path segments and references <../x> (16,379 characters) maps 7,880,704 bytes in the parse, since each reference resolves to a text of the base's length. Acceptance: no query of at most 16,384 characters maps more than 1 MiB in its parse, or it is rejected at the term being parsed, its output as it was; queries whose parse maps less are unchanged. Depends: none.
