---
title: A signature may name one row as data and after |
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T20:26:09.853366+02:00"
---

Problem: one row letter may name both a data row and the row after `|`. `: X ( U | U -- U | U ) ;` is accepted, and so is the quotation type in `: X ( [ U -- U | U -- U ] -- ) drop ;`. A call of the first X ties the caller's data row to its return row, so a later read of the return stack is rejected in the wrong place:

- `: T ( n | U -- n n | U ) X r@ swap swap ;` is E-RETURN-STACK at the first `swap`, not at `r@`.
- `: T ( -- n ) 5 >r [: 7 X r@ swap drop ;] execute r> drop ;` is E-RETURN-STACK at `;]`, where docs/forth-card.md:258 says a quotation literal that reads a return cell it did not push is rejected at the read. Without the call of X it is: `[: 7 r@ swap drop ;]` is rejected at `r@`.

Cause: RCLAUSE-NEUTRAL? (src/core/checker.f:9613) tests only that the return clause is one bare row, the same on both sides.

Acceptance: a letter after `|` that also names a data row anywhere in the same signature, at top level or in a quotation type, is E-BAD-SIGNATURE with the return clause's help, at the letter, and E-BAD-STORED-SIGNATURE in a stored signature; the library's `| U` signatures still pass; docs/forth.md (after `[ in -- out | U -- U ]`) and the return-clause line of docs/forth-card.md state the rule; docs/forth.md:3077-3079 no longer says that a literal which pops a cell its caller pushed is rejected at `;]`; test/top-row-storage-test.f holds both declarations above and a program of each T, rejected at the signature.

Depends: none. Claim: unassigned.
