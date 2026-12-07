---
title: "Give a quotation that recurses its definition's facts"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:58:49.606215+01:00"
---

Problem: a quotation holding `recurse` runs the definition it is in, but its type lacks that definition's facts, so the checker lets it be kept where the same work done directly is rejected. `TYPED-VARIABLE XV [ n -- ]` with `: GT: ( n -- ) [: create , ;] XV ! drop ;` is rejected, since XV's type does not state `creates`; `: GT: ( n -- ) create 0 , [: recurse ;] XV ! drop ;` loads, and a word that runs XV's quotation then makes a name nothing states. Acceptance: the second program is rejected as the first is, at the `!` that keeps the quotation, and it loads with XV's type stating the facts; a quotation that recurses and is only run where it is made stays accepted; a test holds each. Depends: none. Claim: unassigned.
