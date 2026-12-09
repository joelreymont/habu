---
title: "Compile a call's computed arguments in 1 MiB"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:00:36.470991+01:00"
---

Problem: a call of a thousand computed arguments, under 16,384 characters, maps more than 1 MiB to compile, since a value written in place still makes a binding and a rel where it is an IF, a COALESCE or a STR (src/lib/sparql/emit-expression.f LEAF+, SELECT-VALUE, CHOICE-VALUE), and a call builds every argument's form before writing any (ARG-FORMS, +SPLICED-FORMS ~:1713-1724): COALESCE of ?x repeated 5,445 times holds 169,832 bytes of forms at its peak (/home/joel/carl-briefs/zen-load/bdesign-out.md). On emit-test's TYPED-STORE, in bytes: CONCAT of IF(?o,?o,?o) 3,293,184, of COALESCE(?o) 2,015,232, of STR(STR(?o)) 1,638,400, of STR(SUBSTR(?o,1)) 1,343,488, of STR(x:integer(?o)) 1,310,720, of STR(?s) 1,179,648, of (?o<?o) 1,081,344; COALESCE of IF(?o,?o,?o) 1,916,928, of CONCAT(?o) 1,343,488, of LCASE(?o) 1,327,104, of STR(?s) 1,261,568, of STR(STR(?o)) 1,245,184, of STR(?o) 1,196,032, of LCASE(SUBSTR(?o,1)) 1,081,344. Acceptance: an argument holds bytes only from its form to its write; each at most 1 MiB, the worst of each cause held by a heavy family in emit-test.f; statements unchanged; no other family's peak up. Depends: none.
