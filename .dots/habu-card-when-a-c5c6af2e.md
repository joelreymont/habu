---
title: "Card: when a file can open a package"
status: open
priority: 3
issue-type: task
created-at: "2026-11-01T10:26:42.448081+02:00"
---

Problem: docs/forth-card.md section 1 (:50) says `package B` opens a part "in the file or string A is open in", which does not tell a reader what happens when another file opened A. docs/forth.md "Packages" (:149-155) has the rule: a package that a file or string leaves open is its includer's from then on, and a file that began inside a package cannot open one. So when x.f is `package DEMO`, an entry file of `require x.f package P public : X ( -- n ) 7 ; ;package : Y ( -- ) P:X . ; Y ;package` prints 7, while `package DEMO require k.f ;package` with k.f `package K ;package` is E-PKG-CONTEXT at k.f's `package`. Acceptance: the card states both halves in its own words, in the bullet that now has the unclear phrase, and agrees with docs/forth.md. Depends: none. Claim: unassigned.
