---
title: "MATCH an option whose first joined arm is OPTION:NONE"
status: open
priority: 2
issue-type: task
created-at: "2026-11-07T03:59:53.748522+02:00"
---

Problem: after an IF whose first arm is `OPTION:NONE` and whose second holds a payload wider than one cell, the joined value's type argument is settled, yet MATCH calls it open. With `require src/lib/adt/option.f` and `STRUCTURE pr FIELD x n FIELD y n ;STRUCTURE`, `: M ( bool -- n ) IF OPTION:NONE ELSE 10 20 PR:MAKE OPTION:SOME THEN MATCH option none OF 3 ENDOF some OF PR:UNMAKE + ENDOF ;MATCH ;` is E-MATCH-OPEN-ARGS at `option`. It is admitted with the arms exchanged, with a one-cell payload, or when a word or a local typed `option<pr>` takes the value first. The scrutinee test (src/core/checker.f:24614) wants an expanded value and does not expand one whose arguments are settled; habu-match-over-a-7a686f37 reaches the same test through a call. Acceptance: M loads, returns 3 for true and 30 for false, and keeps the cell beneath it; a scrutinee whose argument stays open is still E-MATCH-OPEN-ARGS; test/wide-typed-local-probe.f holds a two-cell payload joined in both arm orders, then bound whole and then matched. Depends: none. Claim: unassigned.
