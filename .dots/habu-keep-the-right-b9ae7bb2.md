---
title: Keep the right stack after a failed catch
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T23:29:06.866591+01:00"
---

Problem: when a judged `catch` fails its quotation's input step, RSCATCH (src/core/checker.f) keeps the cells the quotation takes under the outputs instead of replacing them, so the rejection's inferred line is wrong: `( n n -- ) true [: + ;] catch` infers `n n -- n n bool n`, where a fitting catch of that body gives `n n -- n n n`. Acceptance: a failed catch leaves the row a fitting one of the same quotation would, over the row below its inputs, as a failed call and a failed execute do, and that line reads `n n -- n n n`. Depends: none. Claim: unassigned.
