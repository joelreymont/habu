---
title: Decide whether a pointer to a linear type owns it
status: open
priority: 2
issue-type: task
created-at: "2026-10-28T11:38:54.725606+02:00"
---

Problem: the language does not say what a pointer to a linear type is. After `DEFLINEAR F7C:toky`, `: PTY ( ^F7C:toky -- ) drop ;` certifies, since LIN-TYPE-COUNT* (src/core/checker.f:4549) counts a pointer as holding nothing linear, while dropping the token itself is E-LINEAR-DROP and fetching it through the pointer is E-LINEAR-MEMORY. docs/forth.md:667 and :1937 admit such a pointer as a handle without saying whether it owns anything. To decide: either the pointer is linear, so copying or dropping it is rejected as for the token, or it is a borrow that owns nothing and may be copied and dropped freely. It matters because under the first rule a package can hand out an owned resource as a pointer and the checker will see it released, while under the second such a package leaks without a word and must wrap the pointer in a linear type. Acceptance: docs/forth.md states the one rule, the checker follows it, and test/linear-suite.f holds a copy and a drop of such a pointer with the verdict the rule gives. Depends: none. Claim: unassigned.
