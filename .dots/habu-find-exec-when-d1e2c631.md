---
title: Find execute when a definer evaluates a quotation into its definition
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T21:06:09.689155+01:00"
---

Problem: on master f47c0af5 the suite compiler-native-eval-prefix fails (batch 27; it passed on 00287538): test/compiler/native-eval-prefix.f :58 evaluates `[: 5 ;] execute` into an open definition and is rejected with E-UNDEFINED for `execute`. Acceptance: the suite passes on master; the cause is fixed where it arose (bisected among 1531c44b, 450ecbc7, d7e56433, f47c0af5); the 9351 programs identical. Depends: none.
