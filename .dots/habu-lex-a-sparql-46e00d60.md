---
title: Lex a SPARQL query once
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:09:43.550594+01:00"
---

Problem: src/lib/sparql/lex.f LEX lexes the whole query before the parser lexes it again, only so a lexer rejection precedes a parser one; parse is 12-18% slower for it. Acceptance: the query is lexed once and a rejection reports the first problem in the text; parse measured lower. Depends: none.
