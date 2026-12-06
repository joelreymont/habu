---
title: Name a step the checker accepts in its record-step help
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T20:21:21.023893+01:00"
---

Problem: src/core/render.f OFF-STEP-HELP tells the author to step a record type by its size, but stepping a ^item by `[type] item width>n +` is rejected with the same help (STRUCTURE item DERIVE addr FIELD mark n ;STRUCTURE : NEXT-ITEM ( ^item -- ^item ) [type] item width>n + ; is E-MISMATCH "`a` is stepped by an offset"). A help that names a fix the checker rejects sends the author round in a loop. Acceptance: the help names a form the checker accepts for a ^record stepped to its next record, or drops that clause when the language has none; test/program-diagnostics-test.f checks the new text. Depends: none. Claim: unassigned.
