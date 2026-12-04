---
title: Write a SPARQL CONCAT operand once
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T21:35:55.677743+01:00"
---

Problem: src/lib/sparql/emit-expression.f TEXT+ (:678) writes each non-leaf operand three times (MAX-BYTES+ :645, PLAIN+ :661, GENERIC-TEXT+/CONCAT-BY+ :306/:295), and LEAF-BYTES+/LEAF+ (:636/:622) a copied BIND's whole text each time, so nested IFs in a CONCAT triple at every level (Zen corpus 1627: 52 bounded CASEs). Acceptance: each operand's text appears once in the statement; answers unchanged; no Zen corpus statement slower. Depends: none. Claim: unassigned.
