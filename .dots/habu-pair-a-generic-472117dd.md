---
title: "Pair a generic call's family as its direct form"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T23:47:08.311381+01:00"
---

Problem: a generic word answers otherwise than the same word written for its type, for two causes.
- A call pairs its topmost argument first and fixes the variable to that type (src/core/checker.f U-TYPE, TV-BIND); no later argument widens it. `i64 u8` into `( a a -- a )` is rejected where `u8 i64` passes and `( i64 i64 -- i64 )` takes both; it mirrors for a quotation's input. A constant is let through instead: `: PICK-A ( a a -- a ) drop ;  : L1 ( u8 -- u8 ) 300 swap PICK-A ;` loads, and `5 L1` prints 300 from a u8.
- A variable a family also names takes one cell only (SD-VAR, SD-ARG-AT). With `STRUCTURE by<a> FIELD x a ;STRUCTURE` and `GF ( by<a> a -- a )`, `by<by<i64>> by<i64>` is rejected, though `( a by<a> -- a )` takes the same two types.

Acceptance: a call's variable ends as a type every argument fits, whatever their order, and the call is rejected where there is none; L1 is rejected; no generic call is accepted whose direct form no type accepts; a one-cell record fills a variable that a family also names; cases in test/ptr-elem-test.f hold each. Depends: none. Claim: unassigned.
