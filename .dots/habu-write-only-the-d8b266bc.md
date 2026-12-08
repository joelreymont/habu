---
title: Write only the CTEs a statement reads
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T06:54:20.861216+01:00"
---

Problem: a CTE a group writes at the statement's WITH (IN-STATEMENT, src/lib/sparql/emit-plan.f: a hoist, a walk's steps, a by-branch OPTIONAL's pair) stays when that group is later dropped as matching no source, so the statement writes a CTE nothing reads and sends the parameters only it reads; e.g. the first OPTIONALS case of src/lib/sparql-test.f, where the hoisted pair of a by-branch OPTIONAL reads 'Gone'. Acceptance: every CTE a statement writes is read by its main text or by a CTE it reads, over emit-test, sparql-test and W3C (a probe counts none unread); a test shows a dropped group's CTE is not written. Depends: habu-send-only-the-fb6aef6f.
