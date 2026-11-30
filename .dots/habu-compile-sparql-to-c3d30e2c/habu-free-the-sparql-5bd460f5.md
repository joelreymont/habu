---
title: "Free the SPARQL parse's term interns once PARSE returns"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T21:24:11.004205+01:00"
closed-at: "2026-11-30T22:24:26.513150+01:00"
---

Problem: src/lib/sparql/syntax.f keeps the terms' interns table (16,384 slots of 4 B for 4,101 constants, doubled with its old slots left behind) in the query's arena for the query's life, though only PARSE reads it. Acceptance: the table lives in the parse's work arena, released before SPARQL:PARSE answers; repro.f in 0's query holds 131 KB less after PARSE. Depends: none.
