---
title: Keep argv paths out of interpreted source
status: closed
priority: 2
issue-type: task
created-at: "2026-10-01T23:47:27.324213+03:00"
closed-at: "2026-12-08T10:02:41.329817+01:00"
close-reason: no one shown to meet it
---

Problem: main.f loads an argv file by building source text around its path: ROW (src/habu/main.f) writes `s\" <path>" script-required` rows, escaping the path through APPEND-ESCAPED, and the rows are interpreted, so loading a file depends on an escaper matching the literal's parser. It is an acceptance case of its parent, habu-move-the-interpreter-d35780fa: fix it in the code that stays, never in the machinery the parent replaces.
Acceptance: the path reaches `script-required` as a string argument, never as source text, and APPEND-ESCAPED is deleted; test/argv-path-e2e.f passes.
Depends: none.
Claim: unassigned.
