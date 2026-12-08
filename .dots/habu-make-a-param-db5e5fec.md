---
title: Make a parameter only where the statement writes it
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T14:24:15.830304+01:00"
---

Problem: 21 test compiles (0 of 3,059 Zen corpus queries) still make parameters their statement never reads, which RENUMBER (src/lib/sparql/emit-parameter.f) then rewrites out: a FILTER settles the scan's WHERE false after +CONSTANT (emit-triple.f:284) or TERM+ (emit-expression.f:179) made one; an OPTIONAL's FILTER drops a union branch whose constant +CONSTANT or VALUE-OVER (emit-alias.f:245) made; a later item empties a group after +DATA-ROW (emit-item.f:1190) or +CONSTANT made one; an IN list no entry takes settles false after +NATIVE (emit-filter.f:371); an empty walk never writes the constant SET-CONSTANT (emit-binding.f:1125) made; a constant ORDER BY key is dropped after VALUE-OVER; a head over the byte limit writes only the oversize statement (emit.f:339) after the items made theirs. TERM-TEXT (emit-parameter.f:284) makes a parameter only to read a constant's text. Acceptance: no compile in emit-, pg- (sparql-test) or w3c-test or the Zen corpus makes a parameter its statement does not read, and RENUMBER's rewrite is gone. Depends: none.
