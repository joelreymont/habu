---
title: "Reject an unresolved alloc-byte-len in a scope's length"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T09:21:35.044547+01:00"
---

Problem: SCOPE-ALLOC-LEN (src/core/checker.f about :25519) drops the found flag of SIG-FAM? for NUMBER:alloc-byte-len (a NEWTYPE in src/lib/number/types.f); when the name does not resolve it builds a term with family id 0, a family that is not alloc-byte-len. Acceptance: a probe shows whether a checked program can reach it unresolved; if so it is rejected with a message naming the missing type (or the type is required where SCOPE-ALLOC-LEN needs it), with a test; if not, a comment says why. Depends: none. Claim: unassigned.
