---
title: "A loop's back edge loses a quotation's facts"
status: open
priority: 1
issue-type: task
created-at: "2026-12-07T23:43:33.147737+01:00"
---

Problem: a loop's entry row keeps the type its cells had before the loop, and the back edge accepts a quotation there that does more. `TYPED-VARIABLE XV [ n -- ]` then `: L ( n -- ) [: drop ;] begin dup XV ! drop [: create , ;] over 0 > until 2drop ;` loads: from the second pass XV holds a quotation that makes a name, which `[: create , ;] XV !` is rejected for ("this quotation does more than the type that keeps it states"). A quotation run in the loop in place of kept is charged the same wrong facts, so the definition's own are too few. Acceptance: L is rejected at the back edge, and so is the form that runs the cell; a back edge whose quotation has no fact the entry's lacks loads; the join of an if's two arms gives both arms' facts in either order, each a test beside the kept-facts ones in test/xt-effect-test.f. Depends: none. Claim: unassigned.
