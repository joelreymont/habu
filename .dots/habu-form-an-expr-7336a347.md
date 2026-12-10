---
title: Form an expression once per plan
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T04:48:04.048803+01:00"
---

Problem: FORM-OF (NODE-FORM, emit-expression.f ~:2397) builds an expression's form again for each question asked of it, each cutting the work arena after (PAIR-CLASS-OF emit-filter.f ~:295, IN-CLASS-OF ~:341, ~:948, FORM-SHAPE emit-plan.f ~:1052 and the other FORM-OF callers): on filt890 OPERANDS-FORM's binary branch runs twice per FILTER and ARG-FORM about 50 times per FILTER (/home/joel/carl-briefs/zen-load/vecnew-report.txt, argf4-report.txt). Acceptance: an expression's form is built once per plan however often it is asked; statements identical; no peak up; no corpus case slower. Depends: none.
