---
title: "Keep private words out of a program's reach"
status: open
priority: 2
issue-type: task
created-at: "2026-11-16T02:09:12.705299+01:00"
---

Problem: `XREF-PRIVATE-WL` (src/habu/xref.f:94) is global and answers any package's private wordlist, `search-wl` is public, and a `CAST:` turns any n into a callable, so a program runs a private word of the checker:

    package P
    : TWO ( -- n ) 2 ;
    CAST: >ROW ( n -- [ str str -- bool ] )
    : GO ( -- ) s" TWO" s" -- n n" s" TRUST-DECL-REJECTED?" s" CHECK" XREF-PRIVATE-WL search-wl >ROW execute drop ;
    GO
    : USE ( -- n ) TWO + ;
    USE .

It loads, and USE underflows at run time (E-UNDERFLOW, rc 85). Callers of `XREF-PRIVATE-WL`: src/core/arena.f:66, src/habu/verify-source.f:3058, src/habu/link-copy.f:354, src/habu/t0.f:2294.

A program also reads the dictionary by position: `dbase@` and `ndict@` (src/habu/prims.f:607 and :614), and in src/habu/xref.f `XREF-REC` (:53), `XREF-ADDR>REC` (:61), `LATEST` (:63), the record cell readers after them and `SEAL-NDICT@` (:614). Each bakes into the program an answer that no object's dependencies cover, so a warm build can differ from a cold one.

Acceptance: the program above is rejected at load with E-UNDEFINED at `XREF-PRIVATE-WL`, rc 70; no program reaches a private word through the xref readers; each position reader named above is E-UNDEFINED to a program. Privacy only, no caller check. A test holds it.

Depends: none. Claim: unassigned.
