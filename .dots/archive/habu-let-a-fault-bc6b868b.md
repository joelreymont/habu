---
title: Let a fault reach no catch the checker finds never returns
status: closed
priority: 2
issue-type: task
created-at: "2026-12-30T07:56:49.481306+01:00"
closed-at: "2026-12-30T17:41:14.481157+01:00"
---

Problem: src/core/checker.f RSCATCH (:31507-31530) judges a catch of a literal whose body never returns and holds no throw as never returning (docs/forth.md:2494-2495), but a memory fault (110), or a stack overflow (102) once overflows are thrown, returns to that catch at run time, and the word runs on past what the checker judged dead with the code on the stack: : T ( -- ) [: X ;] catch ; with X looping over a faulting load leaves 110. Joel 2026-12-30 (interview), asked whether the checker may drop that rule so every catch may return: "Drop the rule (Recommended)". Acceptance: the checker judges no catch as never returning, and checks a finally's cleanup and finish after a body that never returns as after one that throws; docs/forth.md states the rule; tests show both; Tender's and Zen's suites pass with the candidate before it is installed, since it rejects code the installed engine accepts. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-catchret.
