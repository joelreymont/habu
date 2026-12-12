---
title: "Pin or drop CLAUSE-REL's copy"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T01:08:48.911376+01:00"
---

Problem: CLAUSE-REL (src/lib/sparql/emit-plan.f) copies a rel into the clause's texts where it neither stays nor is of the clause's allocator, as a scratch rel's region may end before the clause; no test pins the copy: reverting CLAUSE-REL to return a itself changes no SQL in emit-test (TEST-REST-MET included) or the corpus (review pdnrv F6). Acceptance: a test that fails without the copy branch, or the branch and its comment deleted with emit-test and the corpus unchanged. Depends: none.
