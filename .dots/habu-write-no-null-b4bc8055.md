---
title: "Write no null test beside a gate's own meet"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T07:02:19.548433+01:00"
---

Problem: +PIECE-WHERE (src/lib/sparql/emit-binding.f) writes every need's IS NOT NULL through +NULL-TESTS (emit-plan.f) in every piece, also where the piece's own gate, written by +GATE-MEETS through +MEET-EQ's non-strict (x IS NULL OR eq), compares that column with =: emit-test.f's one-gate MINUS case writes t1.o_ref = t2.o_ref AND ... t2.o_ref IS NOT NULL, and each CASE piece t1.o_ref = t3.s AND ... t3.s IS NOT NULL. That breaks emit-plan.f's header rule (no null test where an = of that WHERE reads the column): PostgreSQL counts the null fraction twice, and the subplan's row estimate is low by (1 - nullfrac). Acceptance: no piece writes a null test on a column its own gate's = reads; answers unchanged; each differing corpus statement reads master's rows or fewer within master's time plus a tenth. Depends: none.
