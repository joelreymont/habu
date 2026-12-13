---
title: "Look a token's spelling up once per binding"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T02:04:05.269725+01:00"
---

Problem: (LFIND) is 2.81% cycles / 2.11% instructions on tenderd: TOK-SYM-IMM? (src/core/checker.f:31110) looks up again the spelling LIVE-BIND's HORIZON-FIND just looked up (981k pairings over 1.27M calls); HORIZON-FIND repeats a spelling 316k of 873k times; HEAD-RECORD in CHECKER-QUALIFIED? 487k of 627k; (FIND) via SCOPE-KIND-SYM 309k of 404k. Measured on Zen, tender, tenderd loads, master 0fc87715 (/tmp/jb-real3/out). Acceptance: one lookup per binding, its result (record, immediate flag, scope kind) carried to the words that need it; instructions fall by about those shares; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
