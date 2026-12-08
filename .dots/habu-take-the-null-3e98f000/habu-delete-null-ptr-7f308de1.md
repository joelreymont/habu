---
title: Delete NULL-PTR and reject zero-filled pointer cells
status: open
priority: 2
issue-type: task
created-at: "2026-11-12T08:27:45.380668+02:00"
blocks:
  - habu-convert-habu-s-4e04346b
---

Lane 3 of the null goal. Delete NULL-PTR, the checker's null kind (TVK-NULL, A-NULL, PE-PTR-A-NULL and their arms) and the six PTR- definers (Joel 2026-12-08, interview: NULL-PTR and PTR-VARIABLE, PERSISTED-PTR-VARIABLE, PTR-U8-TABLE, PTR-U8-TABLE-VARIABLE, PERSISTED-PTR-U8-TABLE, PERSISTED-PTR-U8-TABLE-VARIABLE are deleted). Reject, each with a message that says to declare the cell nullable<t> or test the value first: storage that starts zero or that a save writes as zero (TYPED-VARIABLE, TYPED-BUFFER, DYNAMIC-BUFFER, LAYOUT-BUFFER) of a type zero is not a value of (^t has none; nullable<t>, numbers, bool, str and spans have one; a record when each field does; a sum when its first variant does); a FUNCTION: result spelled ^u8; a CAST: from nullable<a> to ^a. Audit the primitive rows with a pointer output; those that can answer zero take the nullable atom. ALLOC:NEW and ALLOC:NEW-IN (src/lib/allocator.f:76, :89) answer zeroed ^t for any t: they take only a type with a zero value, and a record without one is allocated by an ARENA or HEAP declaration's NAME-NEW (94 call lines over a record with a pointer field, 77 in src/lib/sparql). The halves of checks that reject a non-empty string at address 0 go with NULL-PTR, since nothing can then make one (decimal, jsonl, the JSON reader and pointer, XML scalars, byte-edit, EVP, secret), with their tests (decimal-test BAD-DECIMAL-PTR). Acceptance: the goal dot's two programs, `require src/lib/arena.f  TYPED-VARIABLE A ARENA:arena  : USE ( -- ) A 8 ARENA:ALLOC drop c@ . ;  USE` and `require src/lib/vector.f  TYPED-VARIABLE V VEC:vector<n>  V VEC:DELETE` rejected with a named code, each a test; the full suite; the chain check; the consumers (Zen, Tender, Maki, SAP, kai) told before the install. Depends: Convert Habu's nulls to the maybe-null family, Make NAME-NEW take the fields zero cannot fill.
