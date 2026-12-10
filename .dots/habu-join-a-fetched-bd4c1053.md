---
title: Join a fetched quotation with one that reads a local
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T15:19:17.741875+01:00"
---

Problem: a quotation read out of storage keeps the stored type's mark that it reads no local, so joining it with a literal that reads one is E-LOCAL-ESCAPE though the joined value is only run. All three are rejected:

    TYPED-VARIABLE K [ -- ]
    STRUCTURE one FIELD run [ -- ] ;STRUCTURE
    : V ( n bool -- ) {: a:n b:bool :} b IF [: a . ;] ELSE K @ THEN execute ;
    : W ( n one bool -- ) {: a:n o b:bool :} b IF [: a . ;] ELSE o ONE:UNMAKE THEN execute ;
    : X ( n bool -- ) {: a:n b:bool :} b IF K @ ELSE [: a . ;] THEN execute ;

A MATCH arm's payload already joins such a literal (test/engine-suite.f, "a match arm's payload joins a reading quotation"), because MATCH hands it out as a word's output.

Acceptance: the three words load; with `execute` replaced by `K !` each is still E-LOCAL-ESCAPE; a quotation stored through the pointer a fetch read from is still judged by the stored type.

Depends: none.

Claim: unassigned.
