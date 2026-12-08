---
title: "Narrow a FILTER IN's sources as its = does"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:44:22.944463+01:00"
---

Problem: a variable's first FILTER conjunct `=` of it and an UNTYPED? constant fixes it to that term (src/lib/sparql/emit-narrow.f +EQUALITY, BY-TERM), so a triple loses each candidate whose slot cannot hold the term (TERM-FITS?); an IN of it and UNTYPED? constants is only a BY-TEST fix, which decides nothing on a slot whose shape has no `values`, so the triple keeps every candidate: on sparql-test's store FILTER(?b IN ('sap','erp','mrp')) reads the edge, value and base sources through a generic sparql.in where FILTER(?b = 'sap') reads the keyed base slot by its key. Acceptance: such an IN fixes its variable to its terms as `=` does to one, a candidate lost where its slot holds none of them; the IN form reads only the sources the `=` forms of its members read, and on the keyed slot compiles to the key match; answers unchanged. Depends: habu-match-a-keyed-ca615fbf.
