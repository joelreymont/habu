---
title: Generate loops in quotation programs
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T13:57:58.503278+01:00"
---

Problem: test/quotation-facts-test.f draws no loop (0 of 9000 programs contain do, ?do, begin until or begin while repeat), so its gates say nothing about loop typing: the loop-start fix (change olvrkqko) and the loop back edge's lifetimes were tested only by hand. Acceptance: the generator draws the four loop forms carrying quotations (plain and reading locals) across passes, storing, running or dropping them inside and after the loop; its model says which are accepted and which are rejected (E-LOOP-CARRIED, E-LOCAL-ESCAPE); the suite passes on master's engine or each disagreement is reduced and reported as a checker bug or a model error; suite time within 1.5x. Depends: none. Claim: unassigned.
