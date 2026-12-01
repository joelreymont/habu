---
title: "Roll back a caught load's families with its files"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T22:05:10.539248+01:00"
---

Problem: a load that fails inside a catch forgets the words and require rows of the files it required but keeps the type families they declared, so requiring one of those files again declares its families twice and is rejected E-BAD-DECLARATION (duplicate family). Reproducer: t.f declares `ENUM kind plain fancy ;ENUM` and a word; bad.f requires t.f, then names an undefined word; `[: s\" s\" bad.f\" required" evaluate-closed ;] catch` returns 70, after which t.f's word is undefined and `require good.f` (which requires t.f) is rejected at t.f's ENUM. Acceptance: after a caught failed load, requiring a file it required loads with no rejection, with its families and words as that load declares them. Depends: none.
