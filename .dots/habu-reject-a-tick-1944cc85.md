---
title: Reject a tick of no word in a structure body
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T23:24:32.302797+01:00"
---

Problem: tools/check.f --verify-only passes BEGIN-STRUCTURE S-SIZE ' NO-SUCH CELL +FIELD S.A END-STRUCTURE (exit 0) while the run rejects it E-UNDEFINED: the source pre-pass's STRUCTURE-USE (src/habu/verify-source.f, its tick branch) does not judge a tick of a token bound nowhere (found reviewing change zxrlxsky, 2026-12-20). Acceptance: check.f rejects it E-UNDEFINED as the run does, through the pre-pass's one judgment for a top-level run (RUN-MARKS, from zxrlxsky); a test failing before. Depends: change zxrlxsky landed. Claim: unassigned.
