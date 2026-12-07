---
title: Reject a qualified private type as a qualified private word is rejected
status: closed
priority: 2
issue-type: task
created-at: "2026-11-07T00:21:40.126103+02:00"
closed-at: "2026-12-07T19:13:41.304472+01:00"
---

Problem: a qualified word name selects a package's public wordlist only (docs/forth-card.md section 1), but a qualified type name also finds the open package's private type. `package PK private DEFTYPE VREG : RD ( pk:vreg -- pk:vreg ) ; ;package` loads, rc 0, where a call of a private word as `PK:HELPER` is E-UNDEFINED. src/core/type-family.f TFAM-QUAL-IN (:3733) answers a private family when the qualifier is the asking package (:3739). Acceptance: a qualified type in source resolves to a public family only, and RD is rejected with the error an unknown type gets; the bare `vreg` still resolves inside PK; a facts text, which names exact families, still reads back; the tree's own signatures that qualify their package's private type are respelled; a rejected-program test in test/type-decl-suite.f holds RD. Depends: none. Claim: unassigned.
