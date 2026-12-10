---
title: "Compile a call's computed arguments in 1 MiB"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:00:36.470991+01:00"
---

Problem: a call of computed arguments under 16,384 characters maps more than 1 MiB to compile: CONCAT of 1,256 IF(?x,?x,?x) 1,540,096 bytes, COALESCE of them 1,212,416 (/home/joel/carl-briefs/zen-load/argf1-report.txt). Every argument's forms are held from FORM-OF to its write, since the call's folds read them all before any write, at 104 bytes a form record (src/lib/sparql/emit-plan.f form), and CHOICE-FORM's parts and CONCAT-BY+'s places and vars stay until the compile ends (argfplan-out.md there). Acceptance: each at most 1 MiB, the worst of each held by a heavy family in emit-test.f; no argument formed or folded twice; statements unchanged; no other family's peak up. Depends: none.
