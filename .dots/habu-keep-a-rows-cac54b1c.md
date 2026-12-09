---
title: Keep a rows call made in a trial from outliving it
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T20:09:07.453189+01:00"
---

Problem: +ROWS-F (src/lib/sparql/emit-binding.f ~225-240) caches a call's rel in CALL-READ-REL (PLAN-CALLS, made in the query arena at emit.f ~:640) the first time a statement reads it, with parameter numbers NEW-PARAMETER gave; IN-TRIAL (emit-parameter.f ~187-209) forks the parameters into the work arena and drops a trial's on return. If +ROWS-F first runs inside a trial (MARK-NATIVE, emit-expression.f ~:1490, through COLUMN-ARM+ or SPREAD+, possibly via an EXISTS compiled in an expression), the cached rel would name parameters that no longer exist, and a later read reuse it: wrong SQL. Found by reading (/home/joel/carl-briefs/zen-load/cm1-report.txt); no reproducer yet. Acceptance: a query reaching +ROWS-F inside a trial is found or shown impossible; if found, a cached call rel never names a dropped parameter, with an emit test that fails before the fix. Depends: none. Claim: unassigned.
