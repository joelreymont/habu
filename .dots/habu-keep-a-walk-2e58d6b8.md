---
title: "Keep a walk's operator as its number"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T15:55:44.837090+01:00"
---

Problem: a walk's operator is text: walk.op is a str (src/lib/sparql/emit-plan.f:320) filled from TEXT$ (src/lib/sparql/emit-walk.f:67) and compared as text in PLUS? (:77), MORE? (:909), SAME-PATH? (:1102) and SAME-WALK? (:1112), on every compiled walk, while every path node carries its operator number. Acceptance: walk operators are compared as numbers, no text compare of a path operator is left, every query's SQL unchanged. Depends: none.
