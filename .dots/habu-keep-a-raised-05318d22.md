---
title: "Keep a raised kind across an instance's occurrences"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T12:04:03.594571+01:00"
---

Problem: in E-INST-FROM (src/core/checker.f, find by name) a second occurrence of a variable the instance minted rewrites its kind to the saved one; if E-I-QUOT's flow replay (EN-QUOT) raises that variable's kind between the two occurrences, the rewrite lowers it again (found by the block-variable lane, /tmp/jb-ownb, not checked). Acceptance: from the code, whether EN-QUOT can raise a minted variable's kind before its next occurrence; if it can, a program whose verdict changes is built and the rewrite keeps the raised kind, with a test that fails on master; otherwise a one-line comment at the rewrite says why; every other verdict unchanged on the 9351 programs; the nine suites pass. Depends: none.
