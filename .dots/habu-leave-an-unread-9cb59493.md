---
title: Leave an unread BIND value out of the SQL
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T15:48:48.879992+01:00"
---

Problem: src/lib/sparql/emit-alias.f +ALIAS drops a BIND value nothing reads after it only when the value is volatile or builds; any other unread value is still bound through +COPIED, so the SQL carries a derived-table column and parameters no one reads (both-binds in src/lib/sparql/emit-test.f), and the compile builds its text in the lasting statement texts. Acceptance: an unread BIND value adds no column, parameter or text to the SQL; every query's results unchanged; no heavy family's peak rises. Depends: none.
