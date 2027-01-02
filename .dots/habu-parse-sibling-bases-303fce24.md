---
title: Parse sibling BASEs of a long IRI in line with their length
status: open
priority: 3
issue-type: task
created-at: "2027-01-02T15:28:58.416244+01:00"
---

Problem: a query of a long BASE (k bytes) and many siblings `BASE <../SEG/>` with a segment just past sqrt(k) bytes, each with a PREFIX that a name uses, parses in memory that grows with sqrt(k): 354 bytes for each byte of a 1 MB query, where one-letter segments take 4. BASE-HEAD (src/lib/sparql/iri.f) gives a sibling's text a head of its own, k bytes, before it knows whether names will copy any. Siblings `BASE <?qqq>`, and a `BASE <c/>` after each sibling, do the same. Cause: an IRI's text is one head's bytes and one rest, so a text that differs from another in its middle is either copied or made whole. Design to judge first: an IRI as a chain of shared 128-byte pieces (each: the piece before, its bytes) and a rest shorter than one, so two IRIs are equal when their last piece and rest are, a base keeps its pieces' ids in a vector cut at the slash kept, and the square-root rule, REHEAD, GROW-HEAD and LONGER-HEAD go. The view `iri` (prefix, suffix) hands out contiguous text, which Zen reads: settle how a long IRI is read, without a copy for each term, before writing it. Acceptance: ROOM in syntax-test.f holds these three shapes in line with their length, the shapes it holds now stay so, and the corpus parses in no more instructions or memory. Depends: none. Claim: unassigned.
