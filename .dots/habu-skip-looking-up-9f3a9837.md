---
title: "Skip looking up the pending definition's own name in ARITY-CK"
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T13:22:17.317538+01:00"
---

Problem: ARITY-CK (src/compiler/native/definition.f near :289) looks up the pending definition's own name through FIND-SIG < EFFECT-QUERY < SPELL-ARITY: 17,719 calls on the Zen load, all misses, through LIVE-BIND's pending branch (src/core/checker.f near :22578). Measured exactly on the Zen load (/tmp/lfind-probe). Acceptance: the pending name is answered from the pending record without a lookup, with the same answers; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
