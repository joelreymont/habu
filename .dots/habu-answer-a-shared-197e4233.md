---
title: "Answer a shared quotation's uses in any order"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T22:36:50.363434+01:00"
---

Problem: a quotation value of unknown type shared by dup takes one row shape from its first call (x [: drop ;] swap execute gives it [ a -- ]), so a later execute or PICK2 against another row fails or passes by which use comes first; the installed engine rejects one order and loads the other (h1136a/b and four more drawn pairs). Acceptance: each pair answers alike, by the language's stated rule for a quotation value of unknown type, and a test holds one such pair. Depends: none. Claim: unassigned.
