---
title: "Write a walk's WITH where no earlier text is copied"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T09:14:52.771661+01:00"
---

Problem: a rest walk's CTEs sit in a WITH that WRAP (src/lib/sparql/emit-walk.f:1239-1252) puts in a derived table whose nameR body holds everything written before the walk, so each later walk makes PostgreSQL copy all earlier text again (+6,890 KB planner memory per walk over 400 own rows). Acceptance: a walk's CTEs go to the statement's WITH, or the innermost EXISTS's that reads an enclosing row; planner memory per added walk holds no term that grows with earlier text; answers unchanged. Depends: none.
