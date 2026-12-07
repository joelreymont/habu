---
title: "Say that a rejected definition keeps its declared effect"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T22:40:05.746185+02:00"
---

Problem: docs/architecture.md:318-322 is wrong about a check that reports every error. It says a rejected definition is rewound, a mention of it is undefined, and a definition whose first defect is such a mention is counted as rejected without being reported. The check keeps the rejected definition's declared effect, so that later callers are checked against it: MULTI-REJECTED (src/core/check-walk.f:1561) does this, and docs/forth.md:407-410 says so. With `: F ( -- n ) s" x" ;`, `: G ( -- ) F ;` and `: H ( -- n ) F ;`, F and G are reported and H passes. A second definition of a rejected name is E-DUPLICATE-DEFINITION, for a colon word and a definer alike.

Acceptance: the paragraph says that a rejected definition keeps its declared effect for later callers, unless its signature is bad or too big to record, and that each later definition is judged against it and reported on its own.

Depends: none. Claim: unassigned.
