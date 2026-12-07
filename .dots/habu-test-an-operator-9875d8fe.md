---
title: Test an operator range with one word
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T15:55:44.824664+01:00"
---

Problem: src/lib/sparql/emit-expression.f writes 26 operator range tests by hand (`op A >= op B <= and`, `op A < op B > or`) where the rest of SPARQL writes BETWEEN? (src/lib/sparql/lex.f:65), and the builtin-call test `NODE-OP@ OP-STR OP-GROUP-CONCAT BETWEEN?` is written out at expression.f:449, :549, :619 and by hand in emit-expression.f; one meaning is one word (docs/forth-card.md section 1). Acceptance: every operator range test is BETWEEN?, the builtin-call test is one word, every query's SQL unchanged. Depends: none.
