---
title: "A NEWTYPE's type argument meets another by value"
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T22:44:22.897538+02:00"
---

Problem: a NEWTYPE's type argument pairs by value, so a phantom argument widens: `NEWTYPE ph<a>  : G3 ( ph<u8> -- ph<n> ) ;` loads. Through honest generic casts it reads bytes as a cell: `package Q public NEWTYPE ph<a> private CAST: MINT ( ^a -- ph<a> ) CAST: BARE ( ph<a> -- ^a ) public : >PH ( ^a -- ph<a> ) MINT ; : PH> ( ph<a> -- ^a ) BARE ; ;package  8 BUFFER: B  : BYTES ( -- ^u8 ) B ;  : G3 ( Q:ph<u8> -- Q:ph<n> ) ;  : T ( -- n ) 1 B c! 2 B 1 + c! BYTES Q:>PH G3 Q:PH> @ ;  T .` prints 513, where `BYTES @` is E-MISMATCH. TFAM-PK-RESERVE (src/core/type-family.f:753) gives every slot PK-CELL, and PARAM-PAIR-SLOT (src/core/checker.f:5343) pairs only scope, region and PK-TYPE slots strictly; the rest go to CON-OK? (:3476), which widens u8 to n. Decision: a NEWTYPE's slots get PK-TYPE. Acceptance: both programs are rejected at G3 in load and check; `ph<u8>` into `ph<u8>` is admitted; a STRUCTURE field's argument still meets by value (`bx<u8>` into `bx<n>` loads); each is a test. Depends: none. Claim: unassigned.
