---
title: Judge the one-cell rule in every argument order
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:57:53.614436+01:00"
---

Problem: the one-cell rule (src/core/checker.f ONE-CELL-MET, MD-ONE-CELL: "`a` in X's effect is one cell; `by<u8>` is a declared type") gives a generic call different verdicts by argument order. With `STRUCTURE by<a> FIELD x a ;STRUCTURE`, `defer FIRST ( a by<a> -- a )` and `defer LAST ( by<a> a -- a )`, `: Z1 ( by<u8> by<by<u8>> -- by<u8> ) FIRST ;` is accepted and `: Z2 ( by<by<u8>> by<u8> -- by<u8> ) LAST ;` is rejected: the variable met directly by a declared type latches the rejection, while the same variable bound first through `by<a>` passes. Over 472117dd's call matrix, 104 calls depend on order through this rule on master's engine. Acceptance: every argument order of a call gets the same verdict, the one its direct forms give; a test holds Z1 and Z2. Depends: 472117dd. Claim: unassigned.
