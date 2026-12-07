---
title: "Delete the TRUSTED: definer and its flag"
status: open
priority: 2
issue-type: task
created-at: "2026-09-16T15:49:57.940329+03:00"
---

Problem: `TRUSTED:` still defines a word whose body nobody checks, from any program: `TRUSTED: TF ( n -- n ) ; 5 TF .` prints 5, and a foreign package can forge or erase a linear token with it. src defines words with it in src/habu/interpreter.f:2102 and :2804, src/core/pointer-storage.f:15-79, src/core/check-walk.f:2913 and src/core/operand-rows.f:14-28; tests and Tender's source do too. Its machinery is TRUSTED-CELL (src/habu/layout.f:304 and its readers), PE-TRUSTED-ONLY (src/core/checker.f:8855), FL-TRUSTED-ONLY (src/habu/prims.f:86), E-CAP-TRUSTED (src/core/render.f:1932) and the `trusted:` handling in src/habu/verify-source.f. Decision: no flag replaces it; every primitive is typed, and the code-injection primitives and ffi-call are private to their packages. Joel placed this after the incremental-build and test-suite work. Acceptance: every site has a checked form; `TRUSTED:` is E-UNDEFINED, with a test; `rg -i 'trusted:'` finds nothing else in .f and .md files; the machinery is gone. Tests hold that the bodies it let through are rejected under `:` at their own token, in the load and the check: an address laid in undeclared data, a forged or erased linear token, `|` or `--` in a locals group (E-BAD-LOCAL-SHAPE), a bad signature on a `does>` definer's head (the head's line), and `constant` or `variable` in a body. Every body publishes its uses, and a multi-error load goes on past the caller of a rejected word with the right count. Depends: habu-give-tests-a-8d8cdc19. Claim: unassigned.
