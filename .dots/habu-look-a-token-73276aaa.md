---
title: "Look a token's name up once for the interpreter and the checker"
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T12:51:41.434136+01:00"
---

Problem: (LFIND) (src/habu/habu1.f near :3824, via bare-scope-find) is 1.41% of the Zen load, 646,660 calls at 467 instructions each: 60% from FIND-SCOPE < DEF-IMMEDIATE (src/habu/interpreter.f near :2141, every compiled token) and 40% from the checker's HORIZON-FIND < LIVE-BIND (src/core/checker.f near :22341); 38-39% of FIND-SCOPE calls find a name already found in the same definition, and the checker then looks the same token up again. Measured on the Zen load, master dde1a38f (/tmp/jb-real6m/out). Acceptance: one lookup per token serves both the interpreter's compile step and the checker's bind, with every verdict, message and binding unchanged on the 9351 programs; the Zen load's instructions fall by about that share; warm equals cold; the nine suites pass. Depends: none.
