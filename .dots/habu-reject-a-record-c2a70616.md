---
title: Reject a record-at call that widens a generic stride
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T11:42:13.480308+01:00"
---

Problem: src/core/checker.f RECORD-AT-STEP judges the family term's storage size against the family's committed size where record-at is written; in a generic word the argument is a variable, measured as one cell, so it passes, and a call binding it to a type of another storage size is accepted: STRUCTURE wbx<t> FIELD a t FIELD b t ;STRUCTURE, : G ( ^wbx<a> n -- ^wbx<a> ) record-at ; then : H ( ^wbx<two> n -- ^wbx<two> ) G ; (two a two-cell product) and : H8 ( ^wbx<u8> n -- ^wbx<u8> ) G ; are accepted by the installed engine and the width candidate, and G steps 16 bytes over 32- or 2-byte records. F:AT closes the same hole by marking the arguments its stride reads one cell (type-family.f MEMBER-CELLS, CHILD-ABI:INDEX). Acceptance: H and H8 are rejected at the call that binds the argument; G and a call binding a one-cell type are accepted; the suite passes. Depends: none. Claim: unassigned.
