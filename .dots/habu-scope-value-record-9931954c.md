---
title: "Scope value-record and linear names per package"
status: open
priority: 2
issue-type: task
created-at: "2026-10-30T21:55:41.294612+02:00"
---

Problem: VALUE-RECORD and DEFLINEAR names are one program-wide list (src/core/checker.f:9268 TYPE-RESERVED?, :11040 CHECKER-TRY-RECORD), so packages that never see each other's private types collide. `package P1 private VALUE-RECORD box x n END-VALUE-RECORD ;package` followed by the same in `package P2` is E-BAD-DECLARATION; so are a private STRUCTURE box in P1 before a top-level VALUE-RECORD box, the same two in the other order, and one `DEFLINEAR` tail in two packages. docs/forth.md:163, :1505 and :1518 state the present rule. Decision (Joel): both follow the package rules STRUCTURE has, in one change; a package declares its linear type bare (`DEFLINEAR tail`), and `DEFLINEAR PKG:tail` is rejected and its sites migrated; objects and images carry a public or private mark for each linear type and record, with no format version. Acceptance: a packaged type is read bare in its package and, when public, as PKG:name or through `using`; two packages may use one name, keyed by the folded `pkg:tail`; names stay lowercase; a top-level record still claims the global name; each program above loads, and a private type named from outside is rejected, with tests in the type-declaration suites, through a saved object as well; the c2-records-source, c2-view-record-source and c2-bytes-rejections tests merge into them; docs/forth.md states the new rule. Depends: none. Claim: unassigned.
