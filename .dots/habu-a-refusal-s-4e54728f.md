---
title: "Print the inferred effect as it stood at the rejected token"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T12:47:37.174263+02:00"
---

Problem: a rejection's `inferred` note shows types that were bound after the rejected token.

- `: X ( -- ) 1 IF THEN 2 ;`, at `IF`: `n -- n`. The stack held one n, so it is `-- n`.
- `: X ( n -- n ) if 1 then 2 3 4 ;`, at `if`: `n n n -- n n n`.
- `: X ( n -- n ) c@ dup dup dup ;`, at `c@`: `u8 u8 u8 n -- u8 u8 u8 u8`.
- With `STRUCTURE rvbox<a> FIELD v a ;STRUCTURE`, `: X ( rvbox<a> -- n ) {: x :} 0 ;`, at `:}`: it includes the 0 that follows.
- Inside a quotation literal, `: X ( n -- n ) [: ( a -- a ) 1 IF THEN 2 ;] execute ;`, at `IF`: `n -- n`, and nothing says whether that is the definition's effect or the literal's.

`expected` and `found` are the token's own. INFERRED-EFFECT (src/core/render.f:1145) prints the rows; the pin that should hold them at the rejection is ROWS-PIN (src/core/checker.f:1523, described at :14). Why the later binds show through the pin is not yet known.

Acceptance: for every kind of rejection that prints it, `inferred` is the effect up to the rejected token, at the same point for each kind, with a test per kind; inside a quotation literal docs/forth.md says whose effect it is and a test holds it.

Depends: none. Claim: unassigned.
