---
title: Reject an unclosed comment in check.f
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:37:11.056247+01:00"
---

Problem: tools/check.f --verify-only answers rc 0 for a top level holding '( abc' with no ')', and E-VS-UNTERMINATED-DEFINITION for ': FOO ( -- ) ( abc', while loading rejects both with E-UNTERMINATED-COMMENT (src/habu/interpreter.f UNCLOSED). The verifier's NEXT (src/habu/verify-source.f, the COMMENT-END arm) skips to the end without reading FOUND, as STRING-REST does. Acceptance: --verify-only rejects both with the loader's E-UNTERMINATED-COMMENT record at the '(' and rc 70. Depends: none. Claim: unassigned.
