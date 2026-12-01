---
title: "Show AS-IS?'s union guards reachable or delete them"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T20:59:42.693114+01:00"
blocks:
  - habu-split-sparql-emit-cd8e2c9d
---

Problem: AS-IS? (src/lib/sparql/emit.f) answers false when the relation has branches or a union item, but KEEP-BRANCHES keeps branches only when a group's one item is a union and only a LEFT JOIN in that fold sets RELATION-OPTIONAL, so after AS-IS?'s optional test neither guard seems able to hold; no case and no generated query reaches them. Acceptance: a query that reaches one, kept as a test, or both deleted with the reason in AS-IS?'s comment; the random corpus's statements equal. Depends: habu-split-sparql-emit-cd8e2c9d.
