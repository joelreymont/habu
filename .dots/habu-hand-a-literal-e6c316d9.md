---
title: Hand a literal to a scheme at RECURSE and execute
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T15:18:46.435916+01:00"
---

Problem: a direct call takes a plain quotation literal where its effect states a `forall` (src/core/checker.f, BINDER-OPEN opens the scheme's binder for it); RECURSE and `execute` pair the two terms as they stand and reject it. So a word with a `forall` input cannot call itself with a literal another word may hand it:

    require src/lib/c2-memory.f
    : W ( mut-view<p,q,a,u8> forall<l inside q,[ mut-view<p,l,a,u8> -- mut-view<p,l,a,u8> ]> n -- mut-view<p,q,a,u8> )
       0 > IF drop [: ;] 0 RECURSE ELSE C2-MEM:WITH-MUT-LOAN THEN ;

is E-MISMATCH at RECURSE; with another word of the same effect in RECURSE's place it loads. `execute` rejects it too:

    : X ( mut-view<p,q,a,u8> [ mut-view<p,q,a,u8> forall<l inside q,[ mut-view<p,l,a,u8> -- mut-view<p,l,a,u8> ]> -- mut-view<p,q,a,u8> ] -- mut-view<p,q,a,u8> )
       [: ;] swap execute ;

Acceptance: both words load; a literal that keeps the loan, or whose body needs more than the scheme gives, is rejected at all three alike, with the message the direct call gives.

Depends: none.

Claim: unassigned.
