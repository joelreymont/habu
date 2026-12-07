---
title: Reject a stack effect written after the locals group
status: open
priority: 2
issue-type: task
created-at: "2026-10-30T03:11:57.385958+02:00"
---

Problem: a stack effect written after the opening locals group is read as a comment, so nothing checks it. `: WA {: a:n :} ( n -- bool ) a ; 3 WA .` loads and prints 3, though it returns a number where the effect says bool; with the effect before the group it is E-MISMATCH. src/core/util.f:33 (RD32) and 13 words in tools/imgdump.f, the first at :124, are written this way and look checked. Acceptance: a comment of effect shape (`( … -- … )`) directly after a definition's opening locals group, when the definition declares no effect before it, is rejected at its `(`, saying that the effect is misplaced and belongs before `{:`; ordinary comments there and elsewhere in a body are still accepted; the listed words, and any other the rule finds, move their effect first and certify against it; a test holds the rejection and the accepted comment in the load and the check; docs/forth.md and section 2 of the card state the rule. Depends: none. Claim: unassigned.
