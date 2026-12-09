---
title: Pair a phantom family argument as stored
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:42:13.178305+01:00"
---

Problem: a family argument no member names (slot<a> below; Habu's vector<t>, pool<t>, segs<t>, region<q>) pairs
forward (src/core/type-family.f TFAM-PAIR-SLOT), so trusted code may store a parsing quotation in a slot whose holder
states none. This program loads on the installed engine; with `FIELD p ^a` added to slot it is rejected:

    STRUCTURE slot<a> FIELD id n ;STRUCTURE
    TYPED-VARIABLE SV slot<[ -- ]>
    TRUSTED: PUT ( a slot<a> -- ) 2drop ;
    : FILL ( slot<[ -- parses ]> -- ) [: parse-name drop ;] swap PUT ;
    : KEEPQ ( -- ) SV @ FILL ;

Acceptance: a phantom argument pairs as a stored one does (invariant, strict) and the program above is rejected at
KEEPQ; values that meet at a kept variable keep each other whatever the pair kind, so
`[: parse-name drop ;] SV @ PUT` stays rejected; Habu's vector, pool, allocator and sparql tests load.

Depends: the flows feature landing.

Claim: unassigned.
