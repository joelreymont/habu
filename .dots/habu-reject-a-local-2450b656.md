---
title: Reject a local that hides a loop index inside its loop
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T21:42:12.957729+01:00"
---

Problem: a local named `i` or `j` hides the loop index inside a `?do` loop with no message: `: T ( n -- n ) {: i:n :} 0 3 0 ?do i + loop ; 7 T .` prints 21, not 3 (found while building the stored-check memo, where such a local made keys compare wrongly). Locals named i and j are common across Habu and every consumer (thousands of declarations), so rejecting the names is out; the defect is reading such a local where a loop index of the same name is in scope. Acceptance: reading a local named i or j inside a do-loop it encloses is rejected with a message that names the local and the loop and says to rename the local; a census of Habu, Zen, Tender, Maki, kai and SAP lists every site the rejection meets before it lands (a new rejection needs Tender's and Zen's suites before an install); docs/forth.md states the rule; every other verdict unchanged on the 9351 programs. Depends: none.
