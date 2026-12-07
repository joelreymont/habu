---
title: "Keep private words out of a program's reach"
status: open
priority: 2
issue-type: task
created-at: "2026-11-16T02:09:12.705299+01:00"
---

Problem: `BOOT:NAMESPACE-WL XREF-FIND-WL XREF-PKG-PRIVATE` (src/habu/xref.f) answers any package's private wordlist, `search-wl` is public, and a `CAST:` turns any n into a callable, so a program runs a private word of the checker:

    package P
    : TWO ( -- n ) 2 ;
    CAST: >ROW ( n -- [ str str -- bool ] )
    : GO ( -- ) s" TWO" s" -- n n" s" TRUST-DECL-REJECTED?" s" CHECK" BOOT:NAMESPACE-WL XREF-FIND-WL XREF-PKG-PRIVATE search-wl >ROW execute drop ;
    GO
    : USE ( -- n ) TWO + ;
    USE .

It loads, and USE underflows at run time (E-UNDERFLOW, rc 85). `XREF-PKG-PRIVATE` is global for one tool, tools/perf-map-core.f, which wants the qualified name and offset of a code address and whether the word is hb's own.

A program also reads the dictionary by position: `dbase@` and `ndict@` (src/habu/prims.f), and in src/habu/xref.f `XREF-REC`, `LATEST`, the record cell readers after them and `SEAL-NDICT@`. Each bakes into the program an answer that no object's dependencies cover, so a warm build can differ from a cold one. Outside the engine, perf-map-core.f, code-owner.f, code-dump-core.f and tier0-profile.f use them, and tests that count words or walk all records. `XREF-PUBLIC-ENTRY` has only engine users and answers a host address.

Acceptance: the program above is rejected at load with E-UNDEFINED; no program reaches a private word through the xref readers; each position reader named above is E-UNDEFINED to a program; the tools ask the engine for what they want to know by a word that answers no record and no position. Privacy only, no caller check. A test holds it.

Depends: none. Claim: unassigned.
