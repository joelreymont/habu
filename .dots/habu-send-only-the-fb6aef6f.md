---
title: Send only the parameters a statement reads
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T06:05:26.342984+01:00"
---

Problem: compiled statements send parameters their text never reads: on master's emit-test, sparql-test and W3C compiles, 10, 21 and 1 (for example a statement settled false whose constant was numbered anyway); each is bound and typed for nothing, and a site that writes a constant in its column's type cannot drop the jsonb parameter it no longer reads. Acceptance: every statement those suites compile reads each parameter it sends, checked from the dumps' parameter lines; answers unchanged. Depends: none.
