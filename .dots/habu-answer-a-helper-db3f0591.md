---
title: "Answer a helper's call as its body inline where a generic callee meets two inputs"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T10:40:56.157862+01:00"
---

Problem: with TYPED-VARIABLE K0 [ -- ] and defer KEEP2 ( a a -- ), the unsigned helper ': H {: p g :} p g KEEP2 g ;' called as ': Z ( -- ) [: parse-name drop ;] [: ;] H execute ;' with ': U ( -- ) ['] Z K0 ! ;' is rejected (E-MISMATCH: this quotation does more than the type that keeps it states), while the same body inline (': Z ( -- ) [: parse-name drop ;] [: ;] {: p g :} p g KEEP2 g execute ;') loads, on the installed engine too: H's record merges p and g into one variable, so its output carries p's parses. Acceptance: the helper form loads as the inline form does, a helper handed two quotations a callee keeps is still bounded by that callee, and a test holds both forms. Depends: none. Claim: unassigned.
