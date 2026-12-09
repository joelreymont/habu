---
title: Leave no trace of an EXISTS written as true or false
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T19:57:41.815416+01:00"
---

Problem: EXISTS+ (src/lib/sparql/emit-fold.f ~2894-2955) compiles the group before it knows the group is empty; when RELATION-EMPTY? writes `true` or `false`, what the group's compile recorded for subqueries that are never written stays: PLAN-UNJOINED (`held holds or`, ~2927) tells an enclosing EXISTS that a twice-planned EXISTS was written, so it adds OFFSET 0 and loses a pull-up; under ROW-FREE? (~2911) a nested walk's CTE may stay on the statement's list. Acceptance: an EXISTS written as true or false leaves PLAN-UNJOINED and the statement's CTEs as they were before it; each case has an emit test that fails without the fix. Depends: none. Claim: unassigned.
