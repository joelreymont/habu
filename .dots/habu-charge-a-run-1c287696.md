---
title: Charge a run literal for what it is handed
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T15:43:30.525609+01:00"
---

Problem: a literal or tick that hands its input to a word whose input states a fact is charged with that fact wherever it runs, whatever it is handed; a direct call is charged only for what it is handed. With `TYPED-VARIABLE KZ [ -- ]` and `: D ( [ -- parses ] -- ) execute ;`, `: W ( -- ) [: ;] D ;  : K ( -- ) ['] W KZ ! ;` loads, and with `[: D ;] execute`, `[: ( [ -- parses ] -- ) D ;] execute` or `['] D execute` in place of `D` it is rejected at K's store. The same holds for an input inside a record (`qbox<[ -- parses ]>`).

Acceptance: each form loads; each with `[: parse-name drop ;]` in place of `[: ;]` is rejected at K's store; a literal kept in a cell is judged by what the cell's type may hand it; test/quotation-facts-test.f accepts no unsafe program.

Depends: none.

Claim: unassigned.
