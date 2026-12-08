---
title: Answer a definition for a word called dead
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:46:46.168677+01:00"
---

Problem: tools/lsp.f answers [] for a definition request on HELPER in `require test/fixtures/require-check/sibling.f`, `: HELPER ( -- ) ;`, `: G5 ( -- ) exit s" a RQC-WORD:SEVEN b" drop HELPER ;` (a word of the same document, called on the dead path after the E-DEAD-CODE rejection), on master's engine and with 7ddcc6d5's change alike, while a dead call of a required word (`RQC-WORD:SEVEN` outside the string) is answered. Cause not known. Acceptance: the cause found and fixed, and the request answers HELPER's definition; a language-server test holds it. Depends: none. Claim: unassigned.
