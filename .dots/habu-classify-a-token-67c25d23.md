---
title: "Classify a token's spelling once for the per-token tests"
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T10:42:31.854123+01:00"
---

Problem: STR:= (src/lib/string.f:152) is 1.05% of the Zen load (6.23M calls, 30% repeating within a step) from chains of string-literal compares per token: RS-TOK? (src/core/checker.f near :30111), WF-XPORT-K (near :27551, 14 literals), BODY-LOCAL? (src/habu/interpreter.f near :2051). Measured on the Zen load, master dde1a38f (/tmp/jb-real6m/out). Acceptance: each token's spelling classified once for these tests (as the body-token classification by table already does), with the same answers; the Zen load's instructions fall by about that share; output and the 9351 programs unchanged; the nine suites pass. Depends: none.
