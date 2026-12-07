---
title: "Reject an unclosed storage type at its bracket"
status: open
priority: 2
issue-type: task
created-at: "2026-10-01T11:32:12.001352+02:00"
---

Problem: two storage declarations are still diagnosed wrongly. (1) A quotation type with no closing `]` takes the following lines as its type: `TYPED-VARIABLE HK [ n -- n` followed on the next line by `: X ( -- ) ;` is reported at 2:1 as "the type of `HK` names no known type", with the help "declare the type `:`", when the fault is the unclosed `[` on line 1. (2) `0 constant Z` then `Z TYPED-BUFFER B n` is rejected with its place by the load and by tools/check.f in its plain, `--all-errors` and `--json-errors` modes, but `--verify-only` exits 0 with no record. Acceptance: the unclosed quotation type is rejected at its `[`, with a help that says to close it, for a declaration on the last line and for one followed by more source; the named zero count gets the load's record in every mode of the check; a test holds each. Depends: none. Claim: unassigned.
