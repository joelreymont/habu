---
title: "Settle the names of T0's callback entry words"
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T17:35:39.698331+02:00"
---

Problem: the words that give CALLBACK: its C entry have names that do not say what they do, and other names were once chosen for them. NDEFINITION's CALLBACK-STUB! ( n n -- ) asks the compiler to emit an entry for the next definition, and CALLBACK-STUB@ ( -- n ) answers that entry's address (src/compiler/native/definition.f:103, :108); src/habu/t0.f:3460-3461 stores them in CALLBACK-STUB-CELL and CALLBACK-ENTRY-CELL, which src/lib/ffi-callback.f:54-60 runs. So one pair of words reads as a store and a fetch of one thing, and the two cells that hold them are called a stub and an entry. The names once chosen, CALLBACK-REQUEST@ ( -- n n ) and CALLBACK-ENTRY! ( n -- ), name a design in which the compiler reads the request and writes the entry; no such words exist. To decide: whether today's direction stays, and then one name for the request and one for the entry. Acceptance: words, cells and the comment at src/habu/t0.f:3029 use those names and src/lib/ffi-callback-test.f passes, or the present names are kept and this dot is closed. Depends: none. Claim: unassigned.
