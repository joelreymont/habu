---
title: Let a fault reach no catch the checker finds never returns
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T07:56:49.481306+01:00"
---

Problem: src/core/checker.f RSCATCH (:31507-31530) judges a catch of a literal whose body never returns and holds no throw as never returning (docs/forth.md:2494-2495), but a memory fault (110), or a stack overflow (102) once overflows are thrown, returns to that catch at run time, and the word runs on past what the checker judged dead with the code on the stack: : T ( -- ) [: X ;] catch ; with X looping over a faulting load leaves 110. Acceptance: no catch the checker judges never returning ever returns; code the installed engine accepts stays accepted. Depends: none. Claim: unassigned.
