---
title: "Infer a quotation's input through generic DEREF"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T03:06:30.744048+01:00"
---

SWAI card-query.f (habu 6bbd99a5, swai/src/pdm-mcp/card-query.f:595 and :958): an undeclared quotation [: @ DOTNET-EXCEPTION:DEREF ... ;] passed to SEQ:EACH-OF over a vector<nullable<card-predicate>> is rejected, E-MISMATCH, its input inferred as [ ^@nullable.tag<card-predicate> -- ] instead of [ ^nullable<card-predicate> -- ]; DEREF is generic ( nullable<a> -- ^a ). Declaring the effect, [: ( ^nullable<card-predicate> -- ) ... ;], checks (log /tmp/stuart-derefcensus/repro.log, typed.log; engine /tmp/stuart-tree2/tree/bin/hb2, older than master). Find whether master's checker still infers the tag cell, and its cause. SWAI keeps a private PREDICATE copy until then.
