---
title: An empty type application is handled three ways
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T19:00:46.880900+02:00"
---

Problem: an empty type application `<>` is judged differently in each place. `NEWTYPE zt  : E1 ( zt<> -- zt<> ) ;` loads, while `STRUCTURE hb3 FIELD f zt<> ;STRUCTURE` is E-BAD-DECLARATION "type has too many arguments". After `NEWTYPE ph<a>`, `: E1 ( ph<> -- ph<> ) ;` is E-WRONG-ARITY, while `FIELD f ph<>` is "malformed type application". A field's type is read by SD-APP-ARGS (src/core/structure-decl.f:492), and the loose grammar SD-LOOSE-APP (:545) admits `<>` at any arity, as the comment at :644 says. Acceptance: one rule and one reason for `<>` in an effect, a field's type and the loose grammar; a family with no parameters is written without `<>`; each place has a rejected program as a test; the comment matches the code. Depends: none. Claim: unassigned.
