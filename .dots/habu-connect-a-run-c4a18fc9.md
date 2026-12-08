---
title: "Connect a run's items without rescanning them"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T12:06:06.685708+01:00"
---

Problem: CONNECT/LINKED-END (src/lib/sparql/emit-fold.f:948-1056) rescan every item per pick and rebuild the bound vector per call: 18.9% of chain150's compile, about 3% of Zen's (compile-hunt). Acceptance: the same items picked, statements byte-identical, SHARES? calls and +ALWAYS bindings near linear in the items, chain150's instructions lower. Depends: none.
