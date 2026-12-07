---
title: A recursive call keeps a quotation unjudged
status: open
priority: 1
issue-type: task
created-at: "2026-12-07T23:43:33.164012+01:00"
---

Problem: whether a definition keeps a quotation it is passed is known only at its end, so its own recursive call passes one unjudged. `TYPED-VARIABLE XV [ n -- ]` then `: W ( n [ n -- ] -- ) {: a:n q :} a 0 > if a 1- [: create , ;] recurse then q XV ! ;` loads, though `5 [: create , ;] W` outside it is rejected. Acceptance: W is rejected at `recurse` with the rejection the outside call gets; a definition that only runs its input loads, with the keep before the recursive call and after it. Depends: habu-give-a-quotation-babb45c0 (its end-of-definition judgement). Claim: unassigned.
