---
title: "Judge a literal kept by two cells by each keeper's hands"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T05:09:19.107203+01:00"
---

Problem: with `defer QF-RW ( -- renders )`, `TYPED-VARIABLE X0P [ [ -- ] -- parses ]`, `TYPED-VARIABLE XRR [ [ -- renders ] -- renders ]` and `: RUN-K0 ( [ -- ] -- ) execute ;`, the program `: Z ( -- ) [: RUN-K0 ;] dup X0P ! XRR ! ;` is rejected on master at the second `!` ('this quotation does more than the type that keeps it states', note 'it is also kept as [ [ -- ] -- parses ], which does not state renders'), though it is safe: run as X0P's value the literal is handed only [ -- ] and does nothing; run as XRR's it renders, which XRR states. XRR's hand reaches the literal's one input term, rule C (src/core/checker.f:73) charges the literal's owner with renders once that input runs, and X0P's keep judges it; docs/forth.md:3318 bounds a quotation by each type that keeps it where it is handed. Either keep alone loads. Found reduced from model-safe d23/q00242 (/tmp/jb-hold/dumps); it may share the cause of habu-accept-a-run-f61b405b (one owner charged with every use's hands). Acceptance: the program and d23/q00242 accepted, the cause fixed; unsafe variants still rejected (a literal that stores its hand in a [ -- ] cell while XRR keeps it; one that renders by itself while X0P keeps it); the 9351 checker programs change verdict only toward the model; a test in test/xt-effect-test.f. Depends: none.
